# Migrating Motorola source one file at a time

## Introduction

You can assemble a mixed Motorola and opForge project and edit it in VS Code
**without Python**. Desktop reads the supported Motorola forms directly.
AmigaOS also reads a [smaller subset](#amigaos-follow-up) with the same
`mot.i` file. You decide which files to convert and when. A file can keep
Motorola notation while you use opForge modules, sections, placement, output
declarations and `.statement` definitions in the same project.

### Choose a workflow

| Goal | Tool | Python required? |
|---|---|---|
| Produce a linkable unit with supported imports and exports | `opforge --cpu 68000 --syntax mot --hunk-object routine.o routine.s` | No |
| Build a project with legacy files | `opforge --cpu 68000 --syntax mot main.s` | No |
| Convert a line or block in an unsaved buffer | An opForge language server quick fix or **Convert selection to opForge notation** | No |
| Expand a supported call, a selection or a file | [**Expand statement in place**](#expand-statement-in-place) in VS Code | No |
| Find migration blockers or preview a file or directory as a unified diff | [mot_to_opforge.py](../tools/mot_to_opforge.py) | Yes, standard library only |
| Preview imported statements and compare original and expanded binary images | [Assembler-backed diff](#verify-a-batch-from-python) | Yes, plus the Desktop language server |
| Check the supplied fixtures at each migration step, optionally against external vasm | [check_mot_project.py](../tools/check_mot_project.py) | Yes, for this development check |

### Move one file at a time

For new projects, try `.s` for assembly and `.i` for includes. They save two
characters per filename on systems with short name limits. Existing `.asm` and
`.inc` files work alongside them. **The filename does not select a syntax.**

Suppose `main.s` includes `graphics.i`, which in turn includes `palette.i`.
Start with `--syntax mot` and keep that build command throughout the migration.
After converting just the middle file, the project looks like this.

```text
main.s             mot       build default
└── graphics.i     opforge   file header
    └── palette.i  mot       build default
```

**`main.s`**

```asm
start: DC.B $12,$34
       INCLUDE "graphics.i"
last:  DC.B $9a,$bc
```

**`graphics.i`**

```asm
.syntax opforge
middle: .byte $56
        .include "palette.i"
```

**`palette.i`**

```asm
leaf: DC.B $78
```

Running `opforge --cpu 68000 --syntax mot main.s -b demo.bin` emits
`12 34 56 78 9a bc`. The unmarked leaf still uses the build default. After each
include, assembly resumes in the caller's notation. A macro body keeps the notation of its
definition. See [Selecting the grammar](#selecting-the-grammar) for environment
defaults, CLI overrides and the reverse migration.

The [editor action](#editor-actions) changes only the supported
tokens in the selected lines. It leaves the file header alone and never runs
on save. Once the whole file is ready, add `.syntax opforge` at the top.
The optional Python preview includes that header in the proposed diff and
leaves the originals untouched. Reassemble and compare the bytes and important
symbol addresses after each change.

### What compatibility covers

The family adapter handles [selected source forms](#desktop-source-forms)
such as local branches and positional macros. On both editions the shared
[compatibility module](#using-the-compatibility-module) implements `EQU`,
`SET`, section switching, checked data tables, repetitions and explicit
padding. The [safe subset](#safe-subset)
for spelling changes is smaller. To keep alignment checks and range guards
when migrating an imported statement, preview its actual expansion.

A scanner warning means the converter needs a human decision. An instruction
may already assemble, yet have a different size or encoding. In the
[ApolloDemo comparison](#apollodemo-field-check), all four routine bodies match
Willem's patched vasm byte for byte in a flat comparison. Desktop also
assembles all four original files into linkable Hunk objects. You can
[replace one object or rebuild all four](#replace-one-object-in-apollodemo)
without editing the sources, headers or Makefile. The final executable is
identical with the tested compiler and linker. Keep vasm for files outside
the supported subset. See the separate [AmigaOS status](#amigaos-follow-up).

## How this fits into the architecture

The assembler selects a source adapter using the file's syntax and the active
CPU family. Both paths lead back to the same opForge processing.

```text
                   Source file
                        │
                Source syntax profile
                        │
                  Active CPU family
                        │
            Optional family source adapter
                   │           │
             No adapter     68000 + mot
                   │           │
                   │     Motorola rules
                   │           │
                   └─────┬─────┘
                         │
              Normal opForge processing
                         │
             Existing CPU package / VM
                         │
                  Output generation
```

### Relationship with dialects

Consider `opforge --cpu 68000 --syntax mot main.s`. Each part of the command
answers a different question.

| Choice | What it controls |
|---|---|
| `main.s` | Which source to open. Changing the extension to `.asm` leaves the grammar unchanged. |
| `--syntax mot` or a file's `.syntax` header | How to read source notation such as bare `INCLUDE`. |
| `--cpu 68000` or `.cpu` | Which CPU is active at this point in the program. |
| Package dialect, selected with `--dialect` on AmigaOS | Which instruction and operand rules the package provides for that CPU. |
| `.output` or an output option | Which artifacts to emit. Source notation cannot turn a flat binary into a linkable object. |

This separation lets a family add a source notation without duplicating
the package dialect for each spelling convention.

### Where the Motorola rules run

The [file reader](../crates/opforge-core/src/source_syntax.rs) handles the
header once per physical file. It records the effective syntax alongside the
filename and line number. This lets a macro body keep its definition's syntax
even when expanded from another file.

For ordinary opForge syntax the assembler skips adapter lookup. For an active
line eligible for adaptation, the [registry](../crates/opforge-registry/src/registry.rs)
asks the current CPU family whether it handles the selected syntax. Only the
68000 family registers the [Motorola scanner](../crates/opforge-families/src/m68k/mot.rs),
and only for `mot`. Switching to `.cpu 6502` in the same file stops Motorola
processing. Switching back to `.cpu 68000` makes it available again.

| Source in a `mot` file with a 68000 CPU | What the assembler does |
|---|---|
| `    INCLUDE "palette.i"` | Checks the path and expands the bundled `compat.mot` statement. The child reads its own syntax header. |
| `color: DC.B $12` | Checks the operand and emits a byte through the bundled data statement. A migration edit can still suggest `.byte`. |
| `    SECTION gfx,DATA_C` | The shared `SECTION` statement selects Chip RAM and DATA. The section remains open after the statement returns. |
| `    EVEN` | Passes `.align 2, 0` to the shared directive handler. No source file is modified. |
| `    DC.W $1234` | Checks for an even address and emits a word. |
| `.section`, `.output` or `.statement` | Uses the ordinary opForge handlers. |

For constructs that span lines, the 68000 [source translator](../crates/opforge-families/src/m68k/mot_source.rs)
keeps dot-local label owners per physical file. Active macros are shared across
includes within the same module, family and syntax.
It translates one row or a complete [macro or repetition](../crates/opforge-families/src/m68k/mot_structure.rs)
and hands it back to the existing assembly driver with the original line
numbers. Only active code can acquire files. Ordinary opForge source skips
this translator. An adapter can query earlier active declarations in the
current pass. Only sessions that request this during sizing keep that index
during emission. This lets `IFND` handle a repeated include even when the
symbol table already contains values from the previous pass.

The assembler defers statement calls in a nondefault syntax until it knows
the active CPU. Each family adapter can supply a fallback library and a
selector for calls in its profile. Explicit bindings and active legacy macros
take precedence. The assembler loads bundled definitions on demand without
inserting a `.use` into the caller. On both editions `mot.i` uses `i"..."` for the
`SECTION` kind and the register prefixes in `MOVE.W` and `MOVE.L`. The
statement matcher ignores ASCII case only in those literals. Before
substitution or label attachment, the family adapter checks the original
source and the declared keyword, which survives import renaming. The
[family registration](../crates/opforge-families/src/lib.rs) associates
`compat.mot` with its required syntax by module ID, independently of the
library filename. Before accepting imported file, section, data, field or
instruction helpers, the
adapter requires the imported module block to match the supplied source. The check
survives renaming and qualification. A replacement library cannot remove
the alignment checks by declaring the same module ID.

The module owns caller-relative includes, section switching, section kind
and memory mappings, padding calculations, address checks, data emission,
field offsets and selected instruction translations. Its `SECTION` statements
share a flag in the calling module. They emit an ordinary `.endsection`
before each subsequent active open. [Desktop](../crates/opforge-asm/src/asmline_directives_layout.rs)
and [AmigaOS](../native/motorola68000/amigaos/assembler/prepare/sections.asm)
honor `autoclose` at module end or root EOF. Closing at each physical EOF
would interrupt a section selected in an include.

The family adapter checks spelling, operand ranges, labels and bindings.
The [shared template processor](../crates/opforge-core/src/macro_processor.rs)
supplies invocation-local identifiers and iteration over unevaluated names.
The module asks for `.checked` data emission. The shared assembler checks
each field before narrowing and records its relocation, so no adapter has
to generate extra range comparisons. Expansion previews preserve the
address and width checks written in the statement itself.

An explicit editor preview uses the same matcher and substitution path.
The [family adapter](../crates/opforge-families/src/m68k/module.rs) lists
the libraries and names reviewed for inlining. A request-local observer in
[libopforge](../crates/opforge-lib/src/lib.rs) records the source produced
for all selected physical calls in one check with output disabled.
The editor checks the selected embedded source or the imported file against
the reviewed library. It also checks the proposed source in the caller's scope. This keeps both the statement names and the generated code out of the
generic editor logic. To extend this list, check the call in the adapter
and verify that pasting its body into the caller preserves its meaning.
In particular, avoid definitions that depend on private names or scope.

Another CPU family can implement the same optional hook and keep its spelling
rules in its own package. A new named syntax would also need to be registered
as a [source syntax](../crates/opforge-types/src/source_map.rs). The shared
parser, instruction encoders and output writers need no Motorola keyword lists.

### What the tools share

The language server calls the Rust scanner directly on the unsaved buffer.
The Python tool reads the same [replacements and diagnostic messages](../crates/opforge-families/src/m68k/mot_rules.tsv)
and tokenizes files independently. It can therefore preview a directory
without running the assembler. With `--expand-statements` the Python tool
instead requests the same preview from the language server as the editor.
Neither building nor editing starts Python.

When the adapter changes a token for assembly, the parser skips any prepared
parse of the original spelling. The PC assembler uses source origins in the
cache key for acquired source. If a new source map changes the default or a
line's syntax, the assembler discards prepared lines and cached parses.
Setting the same syntax on the command line instead of in the environment
leaves the effective syntax unchanged. The editor revalidates open buffers
when its configuration changes.

Rust callers can set `.source_syntax(SourceSyntax::Mot)` on the builder.
Full source option and engine request literals need the `syntax` field.
See the [AmigaOS follow-up](#amigaos-follow-up) for the native implementation and limits.

## Try a mixed build

Start with the included data fixture. Run these commands from the repository root.

```sh
cargo build --locked --bin opforge --bin opforge-lsp
target/debug/opforge --no-env --cpu 68000 --syntax mot -i crates/opforge-cli/tests/mot/main.asm -b target/demo.bin --labels target/demo.labels
```

This builds the original fixture. To see the proposed change to `middle.i` and
the project-wide report, optionally run

```sh
python3 -B tools/mot_to_opforge.py crates/opforge-cli/tests/mot/middle.i
python3 -B tools/mot_to_opforge.py --report crates/opforge-cli/tests/mot
```

The [preview](../tools/mot_to_opforge.py) writes a unified diff to stdout. Review it, change
the middle file in your project and keep building with the same flags. The example becomes

```asm
.syntax opforge
middle: .byte $56
        .include "leaf.i"
```

The caller and leaf can stay in their original notation. Once every file is converted,
drop `--syntax mot`. The tool also accepts a directory and visits `.s`, `.asm`, `.i` and
`.inc` in sorted order. Any blocker suppresses the entire preview and reports path, line
and reason on stderr. Run it on one file to narrow the review. The tool has no write
mode. It preserves UTF-8 comments, whitespace, line endings and the quoted path. It
declines other encodings, symlinks, unsafe string literals and unknown statements. Even an
instruction that assembles successfully can be outside this small conversion vocabulary.

Use `--report` to group blockers by file, physical line and reason and to see totals
instead of a diff. Both modes return 1 for a blocked scan. Each line gets one primary
reason. The scanner can flag code that opForge already assembles. Its purpose is to
identify what still needs review before converting a file.

## Selecting the grammar

Highest precedence first, the file's `.syntax mot` or `.syntax opforge` overrides
`--syntax mot|opforge`, then `OPFORGE_SYNTAX`, then the built-in `opforge` default.
The CLI validates the build default before loading files. A blank environment
value counts as absent. An explicit option supersedes even an invalid syntax variable.
Use `--no-env` to skip reading and validating all CLI configuration variables.
It leaves the OS environment, including PATH and developer instrumentation, alone.
On both editions, `--cpu` overrides `OPFORGE_CPU`, and `.cpu` can still change the active CPU.
`-D NAME=value` overrides that name in comma-separated `OPFORGE_DEFINES`, ignoring case.

Allow blank lines and semicolon comments before the single optional header.
Put the header before any Motorola-specific spelling, including star banners. A second,
invalid or late declaration is an error at the physical file and line. **Provisional
include rule** — every unmarked file starts with the build default. A caller's
override never leaks into the target or back to its caller. For the reverse migration,
leave the build default at `opforge` and mark each legacy file with `.syntax mot`.
Macro body lines retain the defining file's profile. An included file still chooses
its own profile, including when a macro requests it.

The profile does not select a CPU, package dialect or output. The compatibility
scanner runs only for an active 68000-family CPU and effective `mot` notation.
Selecting another CPU leaves its grammar intact. Shared opForge statements,
including `.module`, `.section`, `.output`, `.statement` and dotted directives,
remain available. Existing package rules still determine instructions and operands.
The AmigaOS package option `--dialect` selects that separate instruction dialect.

## Using the compatibility module

The [compat.mot module](../support/compat/mot.i) supplies ordinary
`.statement` definitions. On Desktop the checked standard forms
are available automatically while a 68000-family CPU and `mot` are both
active. Neither `.use` nor a module search path is needed for these calls.
A converted `.syntax opforge` child does not inherit these defaults.
For an explicit source import, add `-M support/compat` and use `.use`.
The four size-changing [instruction aliases](#instruction-and-sdk-helpers)
always require explicit selection.

For portable results, put explicit imports before the first call that uses
them. If two wildcard imports expose the same statement and a call falls
between the imports, the editions can disagree. In that case Desktop can
select the second import even for the earlier call. AmigaOS uses the first
import until it reaches the second `.use`.

```asm
.module main
    DC.B 1
    EVEN
    EVEN
    DCB.B 3,$7f
after: DC.B 2
.endmodule
```

With this example saved as `main.s`, run the following command from the
repository root.

```sh
target/debug/opforge --no-env --cpu 68000 --syntax mot main.s -b demo.bin --labels demo.labels
```

The first `EVEN` adds a zero. The second emits nothing. The three copies of
`$7f` put `after` at offset 5. The result is `01 00 7f 7f 7f 02`.

| Call | Emission after checks | Conditions |
|---|---|---|
| `SECTION gfx,DATA_C` | [Switch to Chip RAM data](#explicit-section-placement) | Indent the call. Use a plain name and a [supported kind](#explicit-section-placement) with no spaces around the comma. |
| `XDEF _First,_Next` | One `.export` per name | Unqualified labels. Preserve exact case and select Hunk object output. |
| `INCBIN "gfx/map.bin"` | Reads the complete binary beside the invocation | Local double-quoted path. No offsets or slices. |
| `XREF _Left,_Right` | One `.extern` per name with `allow_absolute` | Unqualified names. Requires [object output](opForge-reference-manual.md#standalone-hunk-objects). |
| `INCLUDE "gfx/data.i"` | Searches beside the invocation first | One single- or double-quoted path. If missing locally, one unambiguous `-I` match is allowed. Indent the call and omit labels. |
| `EVEN` | `.align 2, 0` | No operands. |
| `CNOP 0,2` or `CNOP 0,4` | Checked `.align 2, 0, 0` or `.align 4, 0, 0` | Exact operands shown. Stops if two or three padding bytes would be needed. |
| `DC.B "text", $a0, 0` | `.byte .checked("text", $a0, 0)` | Byte expressions and printable ASCII strings. |
| `DC.W $4e7a, $1809, 0` | `.word .checked($4e7a, $1809, 0)` | One or more 16-bit expressions, even address. |
| `DC.L _Left+4,_Right` | `.long .checked(_Left+4, _Right)` | One or more 32-bit fields, even address. Object output preserves relocations. |
| `DCB.B 3,$7f` | `.fill byte, 3, $7f` | Unsigned byte value. |
| `DCB.W 2,$abcd` | `.fill word, 2, $abcd` | Unsigned 16-bit value, even address. |
| `DCB.L 2,$fedcba98` | `.fill long, 2, $fedcba98` | Unsigned 32-bit value, even address. |
| `DS.B 3`, `DS.W 2`, `DS.L 1` | Reserve bytes, words or longs in BSS and emit zeros elsewhere | Word and long rows require an even address. |

Use unsigned decimal or dollar-hex literals for counts and explicit `DCB`
values. In `DC` lists, spaces and tabs may follow a comma. Keep whitespace **before** commas
out of the operand field. The pinned vasm reads only the first word of
`DC.W 1 ,2,3` by default and all three with `-spaces`. For `DCB`, keep the
comma tight on both sides. Use counts from 1 through 65535 for portable `DCB` and
`DS` calls. Desktop also accepts larger `DS` counts and compact products
of positive literal factors, such as `DS.L 1024*128`, up to 2,147,483,647
bytes. Prefer BSS for large reservations. Desktop `DC.W` and `DC.L` lists
also accept compact multiplication and division. An omitted
`DCB` value defaults to zero. `DCB` always emits data and is invalid in BSS.
The shared `DS` statements expand to [`.res unit,count,0`](opForge-reference-manual.md#res).
In BSS the assembler increases the section size without writing a payload.
In CODE, DATA and flat binaries it emits zeros, including at the beginning
and end of the image. A word or long at an odd address remains an error.
The spelling-only converter flags these calls for review because it does
not execute the source or track the active section.

### Linkage lists

The [compatibility module](../support/compat/mot.i) expands a list of
names without reading the values of those symbols. For example, the
following statement works even when the linker supplies both addresses.

```asm
    .statement XREF List<ident>:names
        .for name in .names
            .extern .name, allow_absolute
        .endfor
    .endstatement
```

`XDEF` uses the same loop with `.export .name`. Both accept one or more
names with spaces or tabs around commas. The adapter rejects duplicate
names, case collisions, expressions, missing commas and empty entries,
including through aliases. The scanner still flags linkage for review.

For a pointer table in a Hunk object you can now write this directly.

```asm
    XREF _Left,_Right
    XDEF _Table
_Table:
    DC.L _Left+4,_Right-4,_Left
```

The three long fields hold addends 4, −4 and 0. `_Left` has references
at offsets 0 and 8, `_Right` at 4. Keep each external expression to a
single address base with an absolute addend. An unresolved address in
`DC.B`, `DC.W` or a scalar condition still fails.

### Instruction and SDK helpers

`move.l d0,a1` and `move.w d4,a2` use bundled `MOVE.L` and `MOVE.W`
statements. Only compact `Dn,An` operands qualify. Other operand patterns
continue to the CPU package.

On Desktop and AmigaOS, select four size-changing `mot.i` translations
together with the `vasm-speed` preset. For example, run

```sh
opforge --cpu 68080 --syntax mot --syntax-optimizations vasm-speed -b demo.bin demo.s
```

Both editions support the following fixed choices from vasm's `-opt-speed`.
To request individual translations, replace the preset with one or more
of these flags.

```sh
--syntax-alias SHORT_BEQ=BEQ
--syntax-alias SHORT_BCS=BCS
--syntax-alias RESTORE_A=MOVEM.L
--syntax-alias WORD_FMUL=FMUL.S
```

Use the preset once. Combining it with `--syntax-alias` is an error.
Neither option selects a CPU, source grammar or package dialect. Each
mapping applies only while a 68000-family CPU and `mot` are active.
A file with `.syntax opforge` keeps its normal instruction encodings.
Desktop keeps the preset separate from the four fixed aliases in cache keys.
On the 68080 it makes additional choices as addresses become known.
For the multiply, see the
[immediate value limits](#moving-classic-instructions-on-the-68080).

You can instead scope the choice to a module
with a source import. Avoid binding the same name both ways.

```asm
    .use compat.mot (SHORT_BEQ as BEQ, SHORT_BCS as BCS, RESTORE_A as MOVEM.L)
```

The branch helpers emit `beq.s` and `bcs.s` for a plain target or a resolved
dot-local. The fixed aliases reject zero and out-of-range displacements. The restore helper emits `movea.l (sp)+,aN`
for lowercase `(sp)+,a0` through `(sp)+,a6`. With `a7` the destination is
also the base register and vasm keeps the original `movem.l`. Leave the
restore alias out of a module that needs that form.

On Desktop with `--cpu 68080 --syntax mot --syntax-optimizations vasm-speed`,
the adapter asks the assembler to stabilize instruction sizes. The family
selects short, Apollo extended-short, word or long forms for unsized branches.
Explicit `.B` and `.S` must fit a two-byte form. Explicit `.W` and `.L` remain
fixed. Selected same-section jumps can become branches. Nearby symbols can
use signed PC-relative displacements on `LEA`, moves, selected ALU reads and
unary operations. Cross-section pointers keep their relocations.

Checked `mot.i` statements emit literal shortcuts including `MOVEQ`,
`ADDQ`, `SUBQ`, `ADDIW.L`, `CMPIW.L` and `TST.W`. For example,
`move.l #72,d3` emits `7648`. Decisions that need symbol values, provenance
or displacement ranges stay in the family. The shared assembler tracks
chosen widths across bounded layout passes. An unstable layout fails.
The supported choices cover the [ApolloInvaders check](#apolloinvaders-field-check).
They do not emulate every vasm optimization. In particular, opForge retains
jumps to the next label and zero arithmetic. It keeps `suba.w #$8000,a0`
because subtracting the sign-extended word adds 32768. Replacing it with
`lea -32768(a0),a0` would change the result.

Private segments share work across the public statements.
`MotRequireEven` checks the current address before word and long forms
of `DC`, `DCB` and `DS`. It reports the original operation and never inserts
padding. `MotField` binds a field at `SOFFSET` and advances the offset
by the requested size. Both resolve in `compat.mot` even when the caller
defines a template with the same name.

For selected SDK declarations you can use the following helpers in
place of the corresponding macro definitions. They define symbols without
emitting data. Use ordinary dotted directives such as `.word` to emit data.

```asm
.module main
    STRUCTURE Entry,0
    APTR NextEntry
    WORD Flags
    LABEL EntrySize
    BITDEF Entry,Visible,3
    ENUM 21
    EITEM Start
    .byte NextEntry,Flags,EntrySize,EntryB_Visible,EntryF_Visible,Start
.endmodule
```

Expect `00 04 06 03 08 15`. Keep the calls indented and unlabelled, with
plain names and compact comma-separated arguments. Reserve `SOFFSET` and
`EOFFSET` in the calling module.

| Call | Effect |
|---|---|
| `STRUCTURE name,base` | Define `name` as zero and set `SOFFSET` to the unsigned literal or size symbol `base`. |
| `BYTE`, `UBYTE`, `WORD`, `UWORD`, `LONG`, `ULONG`, `APTR` followed by a field name | Define the field at `SOFFSET` and advance by 1, 2 or 4 bytes. Pointers use 4. No implicit alignment. |
| `STRUCT field,size` or `LABEL field` | Advance by a literal or symbolic size after defining the field. `LABEL` leaves the offset unchanged. |
| `BITDEF base,field,bit` | Define `baseB_field` and `baseF_field` as the bit number (0 through 31) and its mask. |
| `ENUM` or `ENUM base`, then `EITEM name` | Start `EOFFSET` at zero or an unsigned literal. Each item takes that value and increments it. |

### How initializer lists work

The PC module uses one [typed list parameter](opForge-reference-manual.md#typed-list-parameters)
per data statement. A table with sixteen words uses the same definition as a
single word. The 68000 adapter checks the original operands before expansion.
The module checks the address once at the beginning of a word or long row.

```asm
    .statement DC.B List<expr>:values
        .byte .checked(.values)
    .endstatement
```

For `DC.B "text", $a0, 0`, the four bytes of `"text"` and two single
bytes produce `74 65 78 74 a0 00`. Only the explicit zero terminates the
string. **Expand statement in place** keeps the string in
`.byte .checked("text", $a0, 0)`. The spelling-only conversion to
`.byte` uses ordinary text encoding. Review custom encodings separately.

The Motorola adapter accepts decimal and dollar-hex literals, plain
symbols, parentheses and compact `+` or `-` expressions such as
`tableEnd-table`. Each item must fit the signed or unsigned width, for
example −128 through 255 for bytes. [Checked fields](opForge-reference-manual.md#checked-data-fields)
validate forward values when layout settles and preserve supported
relocations. Braces, escapes, internal whitespace, `*` and strings in
word or long lists require review.

### Layout and labels

At offset 2, `CNOP 0,4` produces `4e 71` with the pinned vasm defaults and
`00 00` with `-devpac`. At offset 3 both emit one zero. The statement rejects
the first case and accepts the second. An address check that fails during
assembly points to the `.error` in `mot.i`. After expansion it points into
the calling file.

For an advisory in your own PC or AmigaOS template, use [`.warning "message"`](opForge-reference-manual.md#warning).
It lets assembly continue. Keep `.error` for alignment and other checks
where emitting bytes could change the program.

A bare `INCLUDE` in a 68000-family `mot` file uses the following bundled
definition automatically. You can also import it with
`.use compat.mot (INCLUDE as LOAD)`. The adapter checks both spellings
against the same [local path rules](#safe-subset) before expansion.

```asm
    .statement INCLUDE str:path
        .include .callerpath(".path")
    .endstatement
```

[`.callerpath()`](opForge-reference-manual.md#callerpath) resolves the filename
beside the physical caller. A plain `.include` in this definition would start
beside `mot.i`. The child still selects its own syntax. The assembler resumes
the caller's syntax when the child ends.

Use `name:` for a data label. The bundled `DC`, `DCB` and `DS` also allow a
plain column-one label with an unrenamed directive, as in
`INTName dc.b 'intuition.library',0`. Keep a colon with aliases. The
standalone scanner leaves colonless labels for review. Desktop allows a plain label on a canonical `INCBIN` call.
Keep labels on separate lines for `INCLUDE` and alignment statements. For example, at offset
1 vasm binds `mark: EVEN` to 2. Attaching that label to the generated
`.align` would bind it to 1. The adapter rejects the call even through a
wildcard import, a renamed item or a qualified name.

Each call requires both an active 68000-family CPU and `mot` syntax in the
calling source. A converted include can keep the expanded directives directly.
When converting a whole file, review each expansion and remove unused imports.
The default Python preview and **Convert selection to opForge notation** leave
import-dependent forms for review. In VS Code, use [**Expand statement in place**](#expand-statement-in-place)
while the file still uses `mot` and the import is active.

## Desktop source forms

The following forms require both `mot` and an active 68000-family CPU.
They use the family adapter directly. Indent operations and put bare labels
in column one. Retain opForge's normal dotted directives for converted code.

```asm
WIDTH EQU 2
emit MACRO
    REPT \1
    DC.B \2
    ENDR
    ENDM
    IFNE WIDTH
    emit WIDTH,42
    ELSE
    DC.B 0
    ENDC
```

This emits `2a 2a`. The supported forms have these limits.

- `name EQU value` defines a constant and `name SET value` allows reassignment.
  Use compact scalar expressions with decimal or dollar-hex numbers, plain
  symbols, parentheses and `+` or `-`. For the current address use `here EQU *`
  or a compact offset such as `next EQU *+1`. The SDK subset includes
  multiplication, `<<`, `&`, `!` (bitwise OR), complement and single quoted
  alphanumeric characters. Parenthesize mixed operations. For example,
  vasm evaluates `1+2<<3` as 17 while opForge would produce 24. The adapter
  rejects that spelling. Match the case of case-distinct equates exactly.
  Private `__mot_equ_` names for secondary spellings can appear in
  `--labels`. They cannot be exported.
- Define `.loop:` after a global label in the same file. A simple local
  name can be the last instruction operand, as in `bne.s .loop` or
  `dbra d0,.loop`. Desktop also accepts column-one colonless local labels
  after a global and distinguishes `.start` from `.Start`. Indent dotted
  calls and use colons for names that could be directives. Avoid the generated
  `__mot_local_` prefix. Check branch sizes explicitly.
- Inline star comments can follow completed instructions such as `nop`,
  `moveq #1,d0` and `store d1,(a0)+`. Begin the text with a letter.
  A tab can separate an operand field from a star comment. Keep products
  compact and use semicolons when in doubt. Stars in quoted data remain
  literal. Desktop accepts Latin-1 comment bytes in a Motorola file with
  a 68k build CPU. Non-UTF-8 code or string data still fails. Convert the
  encoding before using the UTF-8 migration tools.
- `PERM #@0032,d1,d1` takes a 12-bit octal immediate. For `BTST` and
  `MOVE.B/W/L` from an immediate literal to a dollar-hex absolute address,
  the adapter selects short addressing only if sign extension preserves
  the address. It leaves explicit widths intact. Use compact operands.
  The active package still checks instruction availability.
- Indent `IF`, `IFEQ`, `IFNE`, `ELSE`, `ENDIF` or `ENDC` and nested
  `REPT` / `ENDR`. Use scalar conditions and counts. Keep CPU changes
  outside repeated blocks.
- Use `IFD name` or `IFND name` for a plain module-level assembler symbol
  outside `REPT` and `MACRO`. Only earlier active declarations count,
  including labels and zero-valued `EQU` or `SET` symbols. Match the case
  exactly. A macro name alone does not count. On Desktop a preprocessor
  substitution of a plain name also counts as defined, even with `-DNAME=0`.
  Use `.ifdef` and `.ifndef` for portable preprocessor tests.
- Define `name MACRO` or indented `MACRO name` before its use in the
  same module and profile, including an earlier active include. Use positional `\1` through `\9` and an indented,
  unlabelled call with matching case. Expansion uses a segment so body
  labels remain global. In a macro identifier `\@` uses
  [`.unique()`](opForge-reference-manual.md#invocation-local-identifiers).
  All nine positional arguments remain available. Temporary names can
  appear in `--labels`. Unscoped `REPT` still forbids label definitions
  and assignments. Use `.bfor` for scoped repetition in converted code.
  Nested macro definitions and named parameters are outside this subset.
- `IFC` and `IFNC` compare two simple quoted ASCII strings after substitution.
  Escapes and embedded matching quotes are unsupported.
- Quoted `INCLUDE` prefers a local file, then searches `-I` directories.
  `INCLUDE <exec/types.i>` searches both locations together. Two distinct
  matches at the same priority are an error. This fallback is specific to
  the reviewed compatibility include. A general `.callerpath()` remains
  caller-relative. Neither form implements Amiga assigns.
- Desktop accepts a single active `INCDIR "Volume:Dir/"` per physical
  Motorola file when the build supplies explicit `-I` roots. The assign
  grants no host access. Supply the actual asset directory yourself.
  A subsequent checked `INCBIN` first tries the caller directory, then
  requires a unique match in those roots. Without `INCDIR` it remains
  caller-only. Traversal, absolute paths and assigns in filenames fail.

### Explicit section placement

Both editions use the same nine `SECTION` overloads in
[`mot.i`](../support/compat/mot.i). Choose `CODE`, `DATA` or `BSS`.
Append `_C` for Chip RAM or `_F` for Fast RAM. Omit the suffix for any
memory. For example, `SECTION gfx,DaTa_c` selects the public overload
below. It calls the same private segment as the other eight overloads.

```asm
    .priv
    MotSwitchSection .segment
        __mot_section_open :?= 0
        .if (__mot_section_open)
            .endsection
        .endif
        __mot_section_open := 1
    .endsegment

    .pub
    .statement SECTION ident:part "," i"data_c"
        .MotSwitchSection
        .section .part,kind=data,memory=chip,autoclose
    .endstatement
```

The 68000 adapter checks the original call, including renamed and
qualified imports. Indent it, omit labels and use a plain identifier
followed immediately by a comma and the kind. The adapter accepts mixed
case in the kind and suffix. It rejects extra fields, unknown flags
and attempts to substitute an unchecked definition.

The first active call initializes `__mot_section_open` to zero and skips
the close. It sets the flag to one and opens the requested section.
The helper is a `.segment` so it updates the calling module's variable.
The call to `.MotSwitchSection` resolves in `compat.mot` even when the
caller defines a template with the same name. The helper stays private.
All nine forms share this variable. Each later call closes the current
section before opening the next one. Reopening a section appends to it.
An inactive call leaves the flag and current section unchanged.

Reserve `__mot_section_open` for the compatibility library. The 68k
Motorola profile gives this variable a fresh initial value on each
assembly pass. An ordinary `:?=` can see the value from a previous pass.
The flag belongs to the calling module. Returning from an include restores
the caller's syntax and leaves the selected section active.

The `autoclose` option is available to an active source profile and its
checked statements. It closes the last section at module end or root EOF.
Two consecutive `.section` opens with `autoclose` still require an
intervening `.endsection`.

**Do not mix Motorola `SECTION` with manual `.endsection` directives.**
This combination is unsupported, even if a particular build assembles
without a diagnostic. The rule applies across includes and statement
expansions. Changing a file's syntax header does not close an open section.

For automatic switching, let the next `SECTION` or the module boundary
close the current section. This example writes a relocatable Hunk object.

```asm
.syntax mot
.cpu 68020
    SECTION gfx,DATA_C
    DC.B 1,2
    SECTION text,CODE_F
    nop
.output "example.o",format=hunk-object,sections=gfx,text
```

Desktop Hunk executable output also supports initial instructions before the
first `SECTION`. With `--hunk` or `.output "game",format=hunk` and no
`sections=` list, it emits the implicit CODE and subsequent concrete sections
in first-declaration order. Reopening a section appends to it. FAST/CHIP flags
and BSS allocation sizes remain attached to each section. An explicit
`sections=` list still controls selection and order. Executable tails use zero padding. Vasm can instead emit a NOP
for a final word of CODE padding. AmigaOS parity for this combined shorthand is pending.

For explicit placement, convert the related section boundaries together.
Pair each ordinary `.section` with its own `.endsection` before using
`.place` or `.pack`. You can still use Motorola data statements inside
those blocks. This example writes `01 02 4e 71`.

```asm
.syntax mot
.cpu 68020
.region ram,0,$ff
.section gfx,kind=data
    DC.B 1,2
.endsection
.section text,kind=code
    nop
.endsection
.place gfx in ram
.place text in ram
.output "out.bin",format=bin,sections=gfx,text
```

A raw binary checks the bytes only. It cannot establish loader placement
or BSS size. On AmigaOS omit memory suffixes for a raw binary. To preserve
the requested memory classes use a [named Hunk object](#named-sections-on-amigaos).

### Moving classic instructions on the 68080

Both editions accept the following Motorola forms. Use the same CPU package
revision on each machine and put the matching `mot.i` on the module path
on AmigaOS. The table shows how to keep the default bytes when changing a
file to `.syntax opforge`. These are manual edits. The Python converter
leaves instruction arithmetic and precision choices to you.

| Motorola source | Explicit opForge source | Instruction words |
|---|---|---|
| `move.l $4.w,A6` | unchanged | `2C78 0004` |
| `fmove.s #6.29*5,FP0` | `fmove.s #$41fb999a.bits,FP0` | `F23C 4400 41FB 999A` |
| `fmul.s #2,FP1` | unchanged | `F23C 44A3 4000 0000` |
| `fmove.w FP1,(A0)+` | unchanged | `F218 7080` |
| `fsub.s #0.1,FP0` | `fsub.s #$3dcccccd.bits,FP0` | `F23C 4428 3DCC CCCD` |
| `move.l (A0,D0*4),A0` | `move.l (A0,D0.w*4),A0` | `2070 0400` |
| `divu.l #18200,D3` | unchanged | `4C7C 3003 0000 4718` |

For a compact scaled index the adapter supplies the default word width
in `MOVE.L` and `MOVEA.L` with an address register destination.
An empty `*` comment separated by whitespace after that complete form
is accepted. Use `;` when converting. The earlier `*` is multiplication.

For `FMOVE.S`, `FMUL.S` and `FSUB.S`, the compact Motorola immediate
accepts `#[-]digits.digits` optionally followed by `*digits`. Keep both
sides of the point. The digits on both sides together, the unsigned
multiplier and the integer product with the point removed must each fit
in nine decimal digits. The adapter rounds the exact product once to the
nearest binary32 value, with ties to even. Scientific notation and general
floating-point expressions are outside this subset. The explicit `.bits`
form supplies the 32 bits directly. Keep the original calculation in a
comment if you expect to edit it later.

To match ApolloCrossDev vasm 2.0g's `-opt-speed` choice for the multiply,
use `--syntax-optimizations vasm-speed` or select just the multiply with
`--syntax-alias WORD_FMUL=FMUL.S` in a `--syntax mot` build.
The adapter selects this `mot.i` statement only for compact
`#n,FP0` through `#n,FP7` with an unsigned decimal integer from 0 to 32767.
In a converted file write `fmul.w #2,FP1` to retain `F23C 50A3 0002`.
The two-byte size difference shifts following labels.

### Moving 68080 vector code

Keep `MOVE16 (A0)+,(A1)+` and the indirect or postincrement forms of
`LOAD`, `PMULA`, `PACK3216`, `UNPACK1632` and `STOREM3` when switching
grammars. The CPU package handles them. Both grammars accept a pair such
as `D2:D3` for `UNPACK1632`. The first register must be even.

Review each mask warning before changing the file header. In the compact
form `STOREM3 Dn,D4..D7,(An)+`, vasm writes the middle register number
into the instruction. The low two bits select one of four modes. The
Motorola adapter checks the registers and calls `MOT_MASK3` in `mot.i` to
warn and preserve the original field.

| Source | Instruction words | Effective mode |
|---|---|---|
| Motorola `storem3 d2,d4,(a1)+` | `FE19 2426` | 0 |
| Explicit opForge `storem3.raw d2,d4,(a1)+` | `FE19 2426` | 0 |
| Canonical opForge `storem3 d2,#0,(a1)+` | `FE19 2026` | 0 |

Use the explicit form for byte comparisons. Check the intended pixel mask
before choosing a canonical mode. The converter leaves this decision to you.
The immediate `#4` remains invalid. Regenerate the AmigaOS CPU package
and use the matching assembler and `mot.i` together.

## Safe subset

This table describes token edits available without executing statements.

| Input | Treatment |
|---|---|
| Indented `INCBIN "gfx/map.bin"` | Rewrites to `.incbin`. Same local path restrictions as `INCLUDE`. |
| Indented `INCLUDE "gfx/data.i"` | Local to the physical source directory. Use ASCII letters, digits, dot, underscore, hyphen and slash. No empty, `.` or `..` components, escapes, assigns or search-path fallback. Rewrites to `.include`. |
| Indented `DC.B $12,34` or `tag: DC.B $12,34` | Unsigned decimal or dollar-hex bytes, optionally mixed with strings. Spaces or tabs may follow commas. Rewrites to `.byte`. Use ASCII identifiers and explicit colons for labels. |
| `msg: DC.B "A,B;C * D",0,'x;*'` | Single or double quotes enclosing nonempty printable ASCII, without backslashes or embedded matching quotes. Spaces, commas, semicolons and stars inside the quotes are data. Preserves the entire operand list. |
| Indented `EVEN` | No label or operands. Emits one zero byte at an odd address and nothing at an even address. Rewrites to `.align 2, 0`. |
| `MOVE.L D0,A1` or `move.w d4,a2` | Rewrite only the mnemonic to `movea.l` or `movea.w`. Use compact `Dn,An` operands and indentation or a colon label. |
| `* Title`, `**Header` or `*****` in column one | Replace only the first star with `;`. Accept a line of stars, a double-star prefix or a star followed by horizontal whitespace and text. SDK banners starting with `*------` or `* ===` also qualify. Leave origin-like `* =` and `*=` forms for review. |
| Blank lines, standalone colon labels and semicolon comments | Preserved. Directive names are case insensitive. |
| Ordinary opForge source | Continues through existing handlers. The formatter and symbol navigation have no new legacy grammar. |

The default 68000 path already accepts undotted `DC.B/W/L`. The adapter adds no
duplicate data encoders. In `mot`, word and long data require the checked module or manual conversion.
A byte of 1 followed by `DC.W $1234` produced `01 12 34` with the pinned vasm defaults
and `01 00 12 34` with `-devpac`. Decide on padding and label placement explicitly.
The [vasm Motorola syntax manual](https://sun.hasenbraten.de/vasm/release/vasm.html#Mot-Syntax-Module)
also describes column-one labels, operand whitespace and the different meanings of
`*`. The prototype rejects column-one legacy directives, ambiguous label forms,
indented star comments and unquoted stars in legacy data. It does not reinterpret existing opForge expressions.

Use a matching assembler, language server, scanner and `mot.i`. Older Desktop
builds could ignore the fill and offset operands. The
[explicit fill](opForge-reference-manual.md#align) in `.align 2, 0` emits the
zero byte even at the end of a binary. With `--fill ab`, opForge's `.align 2`
leaves an internal gap filled with `ab` and omits trailing padding from a raw binary.
The pinned vasm emits `00` in both positions. At offset 1, `mark: EVEN` places
`mark` at 2 in vasm while a label on the replacement would bind at 1. Put a label on
its own line after the padding if you need the aligned address. A standalone label
before `EVEN` binds before the padding in both tools. Escape handling also differs.
For `DC.B "A\n",0` the external assembler emitted `41 5c 6e 00` and an opForge
`.byte` substitution emitted `41 0a 00`. Review escapes, encodings and custom character maps.

For a spelling-only conversion, review DS, DCB, BSS, implicit alignment, CNOP, macros, conditionals, SECTION/Chip RAM,
XDEF/XREF, Amiga assigns and include search order by hand. Verify that local paths
refer to the same files as in the original build. Check the original build options.
[ApolloDemo's pinned Makefile](https://github.com/WDrijver/ApolloCrossDev/blob/96bd2d8977670fc22787c208d732317d0167cb64/Projects/ApolloDemo/Makefile#L52-L107)
uses Hunk objects and the GCC linker. Retain the linker and change one object at a time.
The raw binary comparison below establishes no linkable object equivalence.

### ApolloInvaders field check

Run Desktop opForge from [ApolloInvaders at 81d8bd0e](https://github.com/WDrijver/ApolloInvaders/tree/81d8bd0e6a8eb63d185ffa37adc837ca6917249e).
The source, relative filenames and all 330 assets can stay unchanged.
Use a separate output name to preserve Willem's build.

```sh
mkdir -p build
opforge --no-env --cpu 68080 --syntax mot --syntax-optimizations vasm-speed -Iassets --hunk build/Invaders.opforge src/ApolloInvaders.s
```

Add `-DPERFMETER=1` or `-DBENCH=1` for the other configurations. Use
`--labels build/Invaders.lbl` for a separate symbol file. Expect seven
warnings about raw `STOREM3` mask fields. Keep them visible. `--Werror`
rejects these spellings. The four explicit ApolloDemo aliases in the
editor settings do not enable the additional Desktop optimizations.

To compare from the opForge checkout, point the [checker](../tools/check_apolloinvaders.py)
at the project and external ApolloCrossDev assembler. Python is only
needed for this verification. Use `--variant release` to check one build.

```sh
python3 tools/check_apolloinvaders.py --project "$INVADERS" --opforge target/release/opforge --vasm "$PREFIX/bin/vasmm68k_mot"
```

The checker assembles release, debug, meter and bench into temporary files.
For each variant, `assembly_seconds` measures wall time around each assembler
process, including asset reads and the fresh output write. Checkout setup
and Hunk comparison are outside that interval. Run a release build with
`OPFORGE_PROFILE_PHASES=1` to see where Desktop spends time, then repeat
without profiling for comparison.

In the Desktop phase report, compare `prepare.source_module_loading` and
`pass1.layout_stabilization_retries` separately. A one-shot filesystem
build can discover imports during its first layout. If an active include
or template introduces a module dependency, the assembler restarts with
full discovery before writing output. Prepared sessions and custom source
providers keep eager discovery. All layouts still check operand values
and branch ranges against the current symbols.

The checker compares section order, sizes, memory flags, padded CODE and DATA,
BSS and every relocation including addends. Vasm writes compact relocation
records. Desktop writes full-width records, so hashes differ even when
the loaded images agree. The debug check compares loadable content and
requires a separate opForge label file. It excludes embedded vasm symbols
and line records. This check covers assembly only.

The [AmigaOS release check](#native-asset-and-instruction-checks) assembled
the same unmodified source and 330 assets under FS-UAE with 2 MiB Chip
and 6 MiB Fast RAM. The complete 147,704,096-byte executable matched
Desktop exactly. The other three configurations were checked on Desktop.
Use the pinned ApolloCrossDev assembler as the reference. The separately
distributed AmigaOS vasm 2.0g ran out of memory at 8 MiB. With 256 MiB
of additional Zorro III RAM it produced the same DATA and BSS but a
different CODE section and relocation set. See the [native subset](#native-subset)
for other projects.

The [native performance comparison](performance/vm-efficiency.md#native-statement-render-policy-reuse)
measures the cost of making compatibility statements visible, even when the
source never calls them. It includes both original and converted builds.

### ApolloDemo field check

Desktop assembles the four [original ApolloDemo sources](https://github.com/WDrijver/ApolloCrossDev/tree/96bd2d8977670fc22787c208d732317d0167cb64/Projects/ApolloDemo)
with their original filenames and implicit modules. No wrapper, `.use`,
source conversion or Python step is required. The `vasm-speed` preset covers
the three `-opt-speed` choices used here. The rest of the C build,
including the linker, still uses Willem's toolchain.

Use the assembler from [ApolloCrossDev's installer](https://github.com/WDrijver/ApolloCrossDev/blob/96bd2d8977670fc22787c208d732317d0167cb64/GCC-6.50-Dev-MacOS.sh).
It builds vasm 2.0g with [both Apollo patches](https://github.com/WDrijver/ApolloCrossDev/tree/96bd2d8977670fc22787c208d732317d0167cb64/Compilers/_archives/vasm).
The test used CPU backend 2.8d, Motorola syntax 3.19f and
[DevPac headers at 979237c](https://github.com/WDrijver/DevPac/tree/979237caa1a6adf78a4a62df80012503b04a38c9/Include).
The older vasm 1.8g used for the small fixtures rejects `DBRA.L`.
Keep the long counter in this project.

| Routine | Flat bytes matched | Padded CODE | Linked entry | Build alias and local offsets |
|---|---:|---:|---:|---|
| WaitVBL | 20/20 | 20 | `$94` | `SHORT_BEQ=BEQ`, `wait` at 0 |
| CPUDelay | 26/26 | 28 | `$00` | `SHORT_BCS=BCS`, `.WaitLoop` at `$10` |
| EndianSwap8 | 54/54 | 56 | `$1c` | None. Loops at `$0a` and `$24`, counters at `$1a` and `$2c` |
| TakeOver | 64/64 | 64 | `$54` | `RESTORE_A=MOVEM.L`, `INTName` at `$2e` |

The **164-byte flat comparison** uses temporary copies without linkage,
with two vector headers for TakeOver and definitions for its three unresolved
vectors. All instruction lines stay intact. The **168-byte object code
comparison** uses unmodified inputs, including the original SDK includes
and external references. The objects differ in unit names and symbol/debug
records. Their code, external fields and final linked executable match.

**Branch encodings.** The [68080 package](../crates/opforge-families/src/m68080/package_programs.rs)
now measures `DBcc.L` from the displacement word (instruction address + 2).
For `FDBcc.L` the condition word precedes it, so the base is instruction
address + 4. Both set the low bit after checking the displacement.
The two EndianSwap8 loops encode as `51c8 ffef` and `51c8 fff7`.
This smaller example emits `4e71 51c8 fffd` in both assemblers.

```asm
loop:
    nop
    dbra.l d0,loop
```

The encoding fixes, postincrement `STORE` and `CLR.L An` belong to the
68080 CPU implementation and also work under `--syntax opforge`. The
[explicit size choices](#instruction-and-sdk-helpers) match the two short
branches and the `2c5f` restore selected by vasm with `-opt-speed`.
The Hunk code blocks for CPUDelay and EndianSwap8 each have one extra
`4e71` padding word beyond the flat image.

**Headers and linking.** TakeOver's `XREF _LVOCloseWorkBench` is followed
by an `EQU`. The object defines `EXT_ABS $ffffffb2` (−78). The calls to
`_LVOOpenLibrary`, `_LVOFindTask` and `_LVOSetTaskPri` have zero addends
and type 131 (`EXT_REF16`) fields at `$10`, `$20` and `$28`. The linker
resolves them. This is the verified `jsr d16(a6)` convention for absolute
vectors in this toolchain. Do not infer general PC-relative arithmetic
from the record number. Keep the Apollo linker for this build.
The Desktop linker does not yet consume those absolute definitions and
16-bit references.

Two further probes check DevPac data definitions. The 30-byte layout
probe compares `DateStamp`, `FileInfoBlock`, `FIB` bits and enumeration
helpers. Both assemblers give `ds_SIZEOF=12`, `fib_DateStamp=132`,
`fib_OwnerUID=224`, `fib_SIZEOF=260` and `FIBF_OTR_READ=$8000`.
The second probe reads the 30-header graph used by TakeOver and extracts
2,741 equate names from a vasm listing, including 78 additional spellings
that collide when case is ignored. Every value matches in the 10,966-byte
image with explicit padding. Coverage is limited to this SDK subset.

#### Replace one object in ApolloDemo

Run in a clean ApolloDemo directory with Desktop opForge on `PATH`.
This produces a replacement object for the original link step.

```sh
opforge --no-env --cpu 68080 --syntax mot --syntax-alias SHORT_BEQ=BEQ \
  --hunk-object ApolloWaitVBL.o ApolloWaitVBL.s
```

For all four objects, set `PREFIX` to the installed Apollo GCC prefix,
`OPFORGE` to the absolute path of the Desktop executable and `SDK` to the
DevPac `Include` directory. Use paths without spaces. Start with a fresh
copy of the project. Make does not track changes to the assembler command.

```sh
export PATH="$PREFIX/bin:$PATH"
make PREFIX="$PREFIX" S_COMPILER="$OPFORGE" \
  S_FLAGS="--no-env --cpu 68080 --syntax mot --syntax-optimizations vasm-speed -I$SDK --hunk-object \$@" build
```

The shell preserves `$@` for GNU Make to expand to each object filename.
Use `build` to retain the objects. The checked-in Makefile stays unchanged.

#### Reproduce the ApolloDemo check

Set `APOLLO` to the pinned ApolloCrossDev checkout, `VASM` to the external
patched assembler and `SDK` to the DevPac `Include` directory.

```sh
cargo build --locked --profile test -p cli
python3 -B tools/check_apollodemo.py \
  --project "$APOLLO/Projects/ApolloDemo" --opforge target/debug/opforge \
  --vasm "$VASM" --sdk "$SDK" --verbose
```

The [probe](../tools/check_apollodemo.py) checks the source blob IDs, runs
the original `-Fhunk -m68080 -m68881 -opt-speed -linedebug -kick1hunks`
build with the SDK path, and compares `-Fbin` images in temporary directories.
For each routine it compares the complete opForge object built with the
preset to one built with the individual aliases. It also checks symbol
offsets and the SDK probes. A separate two-call macro
fixture combines `\@` labels, `XDEF` and `XREF` lists and relocated `DC.L`
rows. It compares all Hunk records after the unit name with `-nosym`,
including 28 code bytes, two local pointers, four external references
and two exports.

Append `--toolchain "$PREFIX"` for the C build using Apollo GCC 6.5.0b,
libnix and the NDK. A link-only fixture combines references to an absolute
vector with a `DC.L` table of pointers to a C global. It checks vector
displacements −78 and −74, data addends 0, +4 and −4, and the matching
+4 immediate. It compares every linked byte with the patched vasm build.

The project comparison verifies the pinned C files, headers and Makefile, builds a
fresh reference and replaces each object separately, then the first three
together, then all four. Each relink checks the other objects and the full
executable. Finally it rebuilds both C files and all four assembly files
from scratch with the Make overrides above. Debug paths can change the
digest across runs, so compare both links within one run. This checks
linking only. It does not execute the program on AmigaOS or Apollo hardware.

## Editor actions

For ApolloDemo, put these settings in the VS Code workspace alongside
the SDK include path. They match the Make overrides above.

```json
{
    "opforgeLsp.defaultCpu": "68080",
    "opforgeLsp.defaultSyntax": "mot",
    "opforgeLsp.outputFormat": "hunk-object",
    "opforgeLsp.syntaxAliases": [
        "SHORT_BEQ=BEQ",
        "SHORT_BCS=BCS",
        "RESTORE_A=MOVEM.L",
        "WORD_FMUL=FMUL.S"
    ]
}
```

The four entries in `opforgeLsp.syntaxAliases` match the CLI preset
`--syntax-optimizations vasm-speed`. The client sends these settings on
startup and when they change. The
server does not parse the Makefile. For `--hunk-object`, use `hunk-object`
so that an `XDEF` can bind to a label in the implicit CODE section.
A missing or differently cased label still fails. Use `default` for builds
without that CLI option, including projects that declare their outputs in
source. List only aliases selected by the build. Use `[]` to clear them.
Validation and previews share these settings and write no object files.

Set include paths and defines to match the build. The language server reads
the client settings independently of the shell. Request a quick fix on a
supported line or **Convert selection to opForge notation** on a range.
For example, converting these four lines leaves any surrounding Motorola
source in place.

```diff
-* Graphics data
-        DC.B "Hello",0
-        EVEN
-        INCLUDE "palette.i"
+; Graphics data
+        .byte "Hello",0
+        .align 2, 0
+        .include "palette.i"
```

The action works on touched lines in the current buffer, excluding an ending line
at column zero. It sends one UTF-16 token edit per rewrite in one versioned document
change. A blocked form disables the group. All supported replacements coexist with
legacy source, so the action never changes the header. Saving never converts source.

A valid user-defined `.statement EVEN` can supply its own expansion.
The action conservatively declines possible template collisions, including statement
prefixes in the workspace index and local import aliases. This can block a fix when a
definition is out of scope. An unindexed caller can still supply definitions. The
Python preview works file by file without a symbol index. Check callers for shadowing
before applying its diff to a shared include.

### Expand statement in place

In a 680x0 file using `mot`, the editor can expand all 36 public statement
names in [mot.i](../support/compat/mot.i) when the assembler selects their
reviewed definitions. Standard calls need no `.use`, module wrapper or
local copy of the library. Size-changing instruction aliases must be enabled
in the project or imported explicitly. Match the [workspace settings](#editor-actions) to your build.
For ApolloDemo, use `hunk-object`, the SDK include directory and the three
instruction aliases. Open `ApolloEndianSwap8.s`, select lines 8–9 and run
**opForge: Expand Selected Statements in Place**. Review the diff before
choosing **Apply**.

```diff
-    XDEF _ApolloEndianSwap8
-    CNOP 0,4
+    .export _ApolloEndianSwap8
+    .if ((0 - $) & (4 - 1)) > 1
+        .error "CNOP padding differs with -devpac"
+    .endif
+    .align 4, 0, 0
```

Each name in an `XDEF` list gets its own case-sensitive export. Keep the
`CNOP` check even when no padding is needed today. If earlier code changes
size, two or more bytes of padding could differ from DevPac. This action
uses the definition the assembler selected from the bundled library.
A shadowing declaration cannot authorize a bundled expansion.

For a block of exports and imports, select lines 5–9 in the original
`ApolloTakeOver.s`. Run the same command and check that all five declarations
appear in the preview. The first line exports `_ApolloTakeOver`. The four
`XREF` lines each expand to an `.extern` with `allow_absolute`. Keep that
option so the SDK can define `_LVOCloseWorkBench` later as an absolute
value. The other three names remain external references. You can also
select just the remaining imports after expanding the export.

**Go to Definition** on a use of an external name looks for a matching
`.export` and section label in the workspace, using the exact spelling.
For `allow_absolute` it first looks for a local or included definition.
In ApolloDemo, F12 on `_LVOCloseWorkBench` reaches the equate in
`lvo/intuition_lib.i`. The three calls resolved only at link time take
you to their `.extern` declarations. There is no further source location
when the provider exists only in an object or library.

To try explicit imports, open the [module example](#using-the-compatibility-module)
as the assembly root. Add `.use compat.mot (EVEN, DCB.B)` after
`.module main`. Match the CPU and syntax settings above and add the directory containing
`mot.i` to `opforgeLsp.modulePaths`. With this repository as the workspace
root, use `["support/compat"]`.

1. Put the cursor on a supported imported call and choose
   **Refactor… → Expand statement in place**.
2. Compare the before and after lines. For example, the preview keeps
   the trailing comment and substitutes the operands from the open buffer.

   ```diff
   -    DCB.B 3,$7f  ; colour
   +    .fill byte, 3, $7f  ; colour
   ```

3. Choose **Apply** to change that call in the editor. Dismiss the dialog
   to leave the buffer unchanged. The client rechecks the preview before
   applying it. Saving, changing the syntax header and removing the import
   are separate decisions.

The expansion of `EVEN` uses `.align 2, 0`. The padding follows the current
address if earlier code changes size. For an imported
`INCLUDE "palette.i"`, the preview writes `.include "palette.i"` directly
at the call site. A safe token-only notation fix can also appear alongside
the expansion action. Angle-bracket SDK search is handled by the adapter
and remains in the source.

The preview requires a file-backed document that checks successfully
as a root. For direct imports of the supplied library, item aliases, wildcard
imports and qualified calls are supported. Inactive calls, unsupported labels, invalid
operands, modified libraries and arbitrary user statements produce no edit.
The expansion preview covers the include, data, storage, padding and
`SECTION` helpers. The preview inlines the private segment so the pasted
code needs no access to its name. The flag assignments and conditional
close follow the call's indentation. The final `autoclose` option stays
on the new section.
The result still needs Motorola mode and can coexist with unexpanded
calls. When migrating to explicit blocks, convert the whole sequence,
remove the flag assignments, conditional closes and `autoclose`, and
insert matching `.endsection` directives, including any in other files.
On both editions, an inactive conditional branch skips the original
`SECTION` call and its expanded `.section` form alike. A skipped
`.endsection` cannot close an active section. When converting to explicit
blocks, check that each selected path closes the sections it opens.

`EQU` and `SET` become assignments. SDK field, enumeration and bit helpers
retain their offset and constant expressions. Register moves use the
checked `MOVE.W` and `MOVE.L` patterns. With the ApolloDemo aliases enabled,
eligible branches become `beq.s` or `bcs.s`, and the selected address-register
restore becomes `movea.l`. A local target keeps its source name. A data
label can gain a colon to disambiguate it from an included macro. A
recognized trailing star comment becomes a semicolon comment. The action
declines substitutions that would expose private generated names.

The library check compares all source lines, including comments, and accepts
both LF and CRLF. For a guarded
statement the preview includes the entire block. For example, expanding
`DC.W $4e7a,$1809` gives the following source.

```asm
    .if ($ & 1)
        .error "DC.W requires an even address"
    .endif
    .word .checked($4e7a, $1809)
```

The check stays in place if earlier data changes size. The editor keeps
the original indentation and puts a trailing comment on the final line.
Use a caller-aware build to review includes that depend on an enclosing module.

For a batch, choose **opForge: Expand Selected Statements in Place** or
**opForge: Expand All Statements in File** in the Command Palette.
Small previews show the affected lines in a compact dialog. Larger or
wider previews open in a scrollable, read-only VS Code diff. Use **Apply**
or **Cancel** in the notification. Closing the diff cancels the edit.
One Undo reverses the batch. A selection
ending at column zero excludes that last line. An unsafe candidate
blocks the batch. Unrelated source, imports and the syntax header stay
in place. A file with remaining legacy forms still needs `mot`.

Other clients can implement the `opforge.previewStatementExpansion` command
returned by `refactor.inline`. Pass its first argument (a versioned
`textDocument` and a zero-based `line`) to `opforge/previewStatementExpansion`.
Show `before` and `after`, or report `disabled.reason`. After explicit
confirmation, recheck the response and apply only the unchanged versioned
`edit.documentChanges` using UTF-16 positions.

For a batch, replace `line` with a UTF-16 `range` or `wholeFile: true`.
The response gives the entire document in `before` and `after`. Request
`verifyBinary: true` for a fresh in-memory assembly of both versions.
A match returns `binaryComparison` with `equal` and `bytes`. In a
`hunk-object` workspace this compares the complete object in memory,
including exports and relocations. The default compares flat binary
images. Failure or different bytes disable the request.

### Verify a batch from Python

Save the [module example](#using-the-compatibility-module) as `main.s`.
From the repository root, run these commands.

```sh
cargo build --locked -p lsp
python3 -B tools/mot_to_opforge.py main.s --expand-statements \
  --verify-binary --lsp-path target/debug/opforge-lsp \
  --module-path support/compat --cpu 68000
```

The tool assumes `mot` for unmarked files and prints a unified diff
without writing files. It checks the
versioned edits against the server's preview. Repeat `--include-path`
or `--module-path` to match the build. With a directory, each source
file must work as its own assembly root and have an eligible call. If one fails, the tool withholds
the entire diff. Prefer a single root for includes that depend on a caller.

Verification compares the full binary image for each root, including
gaps. It does not compare individual output declarations, symbols,
relocations or Hunk objects. Use a project build to verify those separately.

## AmigaOS follow-up

The AmigaOS CLI accepts `.s` inputs and finds `.s` and `.i` modules. The
[FS-UAE cases](../crates/opforge-asm/src/tests/compact_cli_input.rs) checked
file and directory input, exact bytes and rejection of ambiguous roots.
The AmigaOS installer includes [`mot.i`](../support/compat/mot.i) under
`support/compat`. Pass that directory with `-M` as shown below. In a source
checkout, or when keeping the module beside a project's entry file, use
the unchanged file from the same revision as the executable. Select a
68000-family CPU and either pass `--syntax mot` or start the file with
`.syntax mot`. The executable checks the module contents.

The following installation check imports the statements explicitly so
both editions must find the installed file. Without `.use`, Desktop can
satisfy these calls from its bundled definitions even when the file is
missing. No Python step is needed.

```asm
.syntax mot
.cpu 68020
    .use compat.mot (DC.B, EVEN, DC.W, DC.L)
    DC.B "ab",$a0
    EVEN
    DC.W -1,2
    DC.L $89abcdef
```

Both editions emit `61 62 a0 00 ff ff 00 02 89 ab cd ef`. The four data
and alignment lines also matched Willem’s patched vasm 2.0g with
`-Fbin -m68020 -devpac`. Save the example as `entry.asm` in a fresh
project drawer. If you installed opForge in `SYS:opForge` on AmigaOS,
run this command from the project drawer.

```text
SYS:opForge/opforge --no-env entry.asm --bin out.bin -M "SYS:opForge/support/compat"
```

On Desktop, replace `tools` with the extracted directory beside the project.
For Windows PowerShell, see the [quick start](../README.md#quick-start).

```sh
../tools/opforge --no-env entry.asm --bin out.bin -M ../tools/support/compat
```

If you installed elsewhere, change both paths to match the chosen drawer.
Keep `mot.i` only in the installation for this check. If the build specifies
`--syntax mot`, start each converted file with `.syntax opforge`. An unmarked
include takes the build default. The caller resumes its own syntax on return.
A macro uses the syntax of its definition. A second, invalid or late header
produces a diagnostic at the physical source line.

### Native subset

| Bare statements | Limits |
|---|---|
| `DC.B`, `DC.W`, `DC.L` | Comma-separated decimal and dollar-hex literals, simple names and sums or differences. A column-one identifier before `DC.B/W/L` may omit the colon. Use a colon on other data labels. Only bytes accept nonempty printable ASCII strings without escapes. |
| `DCB.B/W/L`, `DS.B/W/L` | Unsigned literal counts from 1 through 65535. `DCB` takes an optional unsigned value. Keep commas tight. Omitted values and `DS` give zero bytes in initialized storage. Only `DS` reserves space in BSS. |
| `EVEN`, `CNOP` | No label. `EVEN` takes no operand. `CNOP` takes `0,2` or `0,4` and rejects more than one byte of padding. |
| `INCLUDE`, `INCBIN` | Indent the call. A quoted `INCLUDE` tries the caller directory first, then a unique `-I` match. Angle brackets require a unique match. `INCBIN` stays caller-relative. No assigns, absolute paths or `..` components. |
| `STRUCTURE`, `STRUCT`, `LABEL`, `APTR`, `BYTE`, `UBYTE`, `WORD`, `UWORD`, `LONG`, `ULONG` | The shared statements calculate field offsets with `SOFFSET`. Use literal offsets or simple names. |
| `ENUM`, `EITEM`, `BITDEF` | Use an optional nonnegative base for `ENUM` and a bit index from 0 to 31 for `BITDEF`. |
| `EQU`, `SET`, `IF`, `IFEQ`, `IFNE`, `ELSE`, `ENDC`, `ENDIF`, `REPT`, `ENDR` | Use compact scalar expressions and balance groups in the same file. Keep CPU changes outside repetitions. |
| `SECTION name,CODE`, `DATA` or `BSS` | Switch on the next active `SECTION` or close at module end. For [object output](#named-sections-on-amigaos), append `_C` for chip or `_F` for fast memory. For a placed binary use [explicit section blocks](#explicit-section-placement). |
| `IFD`, `IFND` | Test an earlier active declaration at module level with its original spelling. Use `.ifdef` or `.ifndef` for preprocessor defines. |
| `IFC`, `IFNC` | Compare two simple quoted ASCII strings. |
| `XDEF _First,_Next` | Export exact module-level label names in selected object sections. Keep commas tight. |
| `XREF _Vector,_Other` | Declare external names before use in a standalone object. The shared statement allows a later absolute `EQU`. |
| `MACRO`, `ENDM` | Positional parameters `\1` to `\9` and `\@` in identifiers. Indent calls and match the definition’s case. A trailing comma can omit a final argument on a selected legacy macro call. |

Place word and long data at even addresses. The shared statements diagnose
misalignment. The adapter checks both the visible name and selected declaration
before expansion, including renamed and qualified imports. For compact `MOVE.W` and `MOVE.L` from a data register to an address
register the 68k adapter requests the shared
statements. For selected short branches, word multiplies and single-register restores it
requests the corresponding helper only on a matching operand. Other
forms still use the CPU encoder. The adapter handles explicit absolute
operand widths, dot-local names,
octal `PERM` immediates and trailing `*` comments after recognized complete
operands. Use `--syntax-optimizations vasm-speed` for the whole group
or select `--syntax-alias SHORT_BEQ=BEQ`,
`--syntax-alias SHORT_BCS=BCS`, `--syntax-alias RESTORE_A=MOVEM.L` or
[`--syntax-alias WORD_FMUL=FMUL.S`](#moving-classic-instructions-on-the-68080) explicitly.
These choices enter the incremental key. The adapter preserves the width of
unsigned literals such as `$ffff7fff` in long immediates.
SDK field declarations such as `LONG id_UnitNumber * unit number` allow
a trailing star comment after a complete field name. In `STRUCT` the comment
must follow a literal size and a tab or at least two spaces, as in
`STRUCT ci_nxtlist,0   * UNION`. Keep arithmetic expressions compact.
This rule leaves the location counter inside expressions unchanged.

### Assignments and declaration tests

The shared [compatibility module](../support/compat/mot.i) uses the invocation
label as the name to define. For example, `Limit EQU 3` defines a constant
and `Count SET Limit+1` sets a variable. Neither defines an address label.

```asm
    .statement EQU label:name expr:value
        .name = .value
    .endstatement

    .statement SET label:name expr:value
        .name := .value
    .endstatement
```

Keep Motorola assignment names in column one, without a colon. Use canonical
`EQU` and `SET` spellings, in any letter case. Renamed calls cannot perform
the adapter's expression and case checks. Use compact expressions, parenthesize
mixed arithmetic and shifts, and use semicolons for comments. The family
adapter still handles the location counter `*`, operator spelling and SDK
name collisions before the shared statements run. Expand these assignments
by hand only after checking those differences.

For new opForge conditions, [`.declared(name)`](opForge-reference-manual.md#declaredname)
lets a template test an earlier assembler declaration. Motorola `IFD` and
`IFND` retain their stricter spelling and scope checks.

#### Proposed paired statements for control blocks

`IF` and `REPT` boundaries remain in the family adapters. An ordinary
statement cannot safely emit an unmatched `.if` because a skipped branch
would never invoke the statement that emits its `.endif`.

A future paired signature would register an opener, an optional alternative
and one or more matching terminators together. The scanner could then match
nested groups even in inactive branches, without evaluating their operands.
The template would receive the active opener's captures and each body as
a separate `List<Instruction>` with its source locations and definition-site
syntax. It could select one body or iterate over it. A repetition must
evaluate the count once, including zero, and retain the existing iteration
limits. A skipped group must perform no includes, declarations or mutations.

Before enabling this, check nested `IF` inside `REPT` and the reverse,
duplicate `ELSE`, mismatched or missing terminators, and inactive groups
containing invalid operands. A preview should cover a whole matched group.
This is a design proposal. No new block syntax is accepted.

### Case-sensitive SDK names on AmigaOS

Under `mot` on a 68k target, declare each case-distinct `EQU` spelling before
use. For example, these names refer to two different constants.

```asm
DRI_VERSION EQU 2
dri_Version EQU 4
    DC.W DRI_VERSION,dri_Version
```

Both editions emit `00 02 00 04`. Names from an included file are available
in the same module. This also covers a field defined by an SDK macro such
as `UWORD`. The first spelling keeps its ordinary binding. The
[family adapter](../native/motorola68000/amigaos/packages/source_equates.i)
keeps secondary spellings private to the module and projects the selected
name into instruction operands and template arguments. Avoid the reserved
`__mot_equ_` prefix. This does not change ordinary opForge lookup.

An unknown spelling after a collision is an error. So is introducing a
second spelling after an earlier ambiguous use. A guarded case alias can
use `IFND NewName` immediately followed by `NewName EQU newname` when
`newname` was already declared. Changing just the case of a guard does
not let an unrelated definition through.

### Standalone CODE objects on AmigaOS

Put [`mot.i`](../support/compat/mot.i) beside the source or on the module
path. With Willem’s original file, run this command in the project directory.

```sh
opforge ApolloWaitVBL.s --cpu 68080 --syntax mot --syntax-optimizations vasm-speed --hunk-object ApolloWaitVBL.o
```

Use the same preset for all four routines. It shortens the branches in
`ApolloWaitVBL.s` and `ApolloCPUDelay.s`, leaves `ApolloEndianSwap8.s`
unchanged and selects the register restore in `ApolloTakeOver.s`.
For the takeover routine, also supply the SDK include directory. For
example, with the headers in `Work:Include` run

```sh
opforge ApolloTakeOver.s --cpu 68080 --syntax mot --syntax-optimizations vasm-speed -I Work:Include --hunk-object ApolloTakeOver.o
```

None of these files needs a module wrapper or an explicit import.
`XDEF` comes from the same `mot.i` on both editions. It expands to one
`.export` per name. In ordinary opForge notation you can use `.export`
directly without enabling a compatibility profile.

The [object writer](../native/motorola68000/amigaos/assembler/output/artifact_object.i)
uses the output basename as the `HUNK_UNIT` name. With `--hunk-object` it
emits an implicit `CODE` hunk. Motorola `SECTION` switches can add named
hunks after it. Local 32-bit addresses use `HUNK_RELOC32`
with section-relative addends. A proven same-section displacement needs no relocation. `HUNK_EXT`
holds sorted `EXT_DEF` records with exact label spelling and byte offsets.
A trailing half-longword gets `4e 71` padding. Odd byte lengths use zeros.
`.pub` visibility alone does not publish a linker symbol. Missing, duplicate,
wrong-case and absolute label exports are errors.

Use `.extern _Vector` for a strict import. The shared `XREF` statement
expands to `.extern _Vector, allow_absolute` for each name. This permits
a later immutable integer definition such as `_Vector EQU -78`. It resolves
local uses and produces an `EXT_ABS` definition. Earlier definitions, labels
and mutable assignments conflict with that declaration. Names still external
at emission use `EXT_REF32` for 32-bit absolute fields and `EXT_REF16` for
the verified 68k `jsr _Vector(a6)` displacement. A single name can have
both kinds of reference. The field stores its addend. Do not apply a
PC-relative adjustment to the Apollo library vector.

An open import supplies a relocation target. It cannot determine a branch
condition, loop count, fill size, reservation or alignment boundary. Local
address tests used by `CNOP` and the data statements still work.

In `ApolloTakeOver.o`, the absolute definition is `_LVOCloseWorkBench`
(`$FFFFFFB2`). The three type-131 references are `_LVOOpenLibrary` at
`$10`, `_LVOFindTask` at `$20` and `_LVOSetTaskPri` at `$28`. Use the
external Apollo linker to resolve the three calls.

On either edition use `opforge routine.s --hunk-object` for `routine.o` or
`opforge -i routine.s --hunk-object custom` for an extensionless `custom`.
Keep the input first when omitting the path. A separate Hunk output in
the source can share the implicit selection at a distinct path. AmigaOS
requires that shared selection when combining these outputs.

### Named sections on AmigaOS

To put code, initialized data and uninitialized storage in one relocatable
object, use a [source output declaration](opForge-reference-manual.md#standalone-hunk-objects)
on either edition. Run `opforge sections.s` with the
[example](../tools/fixtures/mot/sections.s) and `mot.i` in the same directory.
It ends with this declaration.

```asm
.output "out.bin",format=hunk-object,sections=text,gfx,work
```

The filename is arbitrary. The example uses `out.bin` for byte comparisons.
Use `routine.o` for a linker input. The sections appear in the listed order.

| Source | Object contents | Export offset |
|---|---|---|
| `SECTION text,CODE_F` | 12 bytes of fast-memory code with a relocation to `gfx` | `_C` at 2 |
| `SECTION gfx,DATA_C` | 13 data bytes padded to 16 in chip memory, with relocations to `work` and `text` | `_D` at 4 |
| `SECTION work,BSS` | Eight bytes reserved in any memory, no payload | `_B` at 6 |

Both initialized sections reference `_E`. The data reference carries an
addend of −4. The linker resolves it. In ordinary notation, use
`.section gfx,kind=data,memory=chip`. Specify memory once and keep it
consistent when reopening a section. The example reserves two bytes
with `DS.B 2`, four with `DS.L 1` and two with `DS.W 1`. The exported
`_B` label sits between the long and the word.

The [comparison script](../tools/check_apollodemo.py) removes only the
opForge syntax, CPU and output declarations for vasm. Both assemblers
read the same section bodies. It compares all 244 bytes following
the variable-length `HUNK_UNIT` name. Desktop and AmigaOS also check the
full 260 bytes against the same hand-derived records.

### Shared template features

The `List<Instruction>` spelling for macro and segment bodies uses the
existing native structured capture path. Focused FS-UAE runs checked 46
descriptor cases and 12 capture and replay cases.

Both editions now expand [typed data lists](opForge-reference-manual.md#typed-list-parameters)
in statements, macros and segments. For example, a `List<byte>` parameter
turns `"text", $a0, 0` into six bytes. A `List<expr>` parameter keeps three
expressions. Both editions also report [`.warning`](opForge-reference-manual.md#warning)
in active template bodies. Rebuild the AmigaOS CPU support packages for BS54
alongside the executable. The [list tests](../crates/opforge-asm/src/tests/native_data_lists.rs)
and [diagnostic tests](../crates/opforge-asm/src/tests/native_error.rs)
compare the AmigaOS CLI in FS-UAE with fresh PC runs. These checks used a
64 KiB guest stack (`OPFORGE_FS_UAE_GUEST_STACK_BYTES=65536`).

Both editions support caller-relative template includes. The
[caller path tests](../crates/opforge-asm/src/tests/native_caller_path.rs)
exercise the exact `INCLUDE` definition from `compat.mot` in an ordinary
opForge module on 68020 and 6502 targets. The FS-UAE checks cover path
selection and template expansion. They do not enable the Motorola source
profile on AmigaOS.

### What runs from the shared module

Both editions support [`.unique()`](opForge-reference-manual.md#invocation-local-identifiers),
[`List<ident>` and lexical iteration](opForge-reference-manual.md#iterating-over-names)
and [checked data fields](opForge-reference-manual.md#checked-data-fields).
These are general language features. The [FS-UAE comparison](../crates/opforge-asm/src/tests/native_template_fields.rs)
uses the entire [`mot.i`](../support/compat/mot.i) unchanged on both sides.
It exercises these calls inside a 68020 module.

```asm
    .use compat.mot as m
    m.DC.B "text", $a0, 0
    m.DC.W -1,2
    m.DC.L $89abcdef
```

Both produce `74 65 78 74 a0 00 ff ff 00 02 89 ab cd ef`. Replacing the
first line of data with `m.DC.B 1` makes the word misaligned. The statement
reports `DC.W requires an even address`. The native diagnostic can show the
template line against the entry filename. Search for the message in `mot.i`
if the line does not match the call.

The same three data lines without the `m.` qualifier also matched Willem’s
patched vasm 2.0g with `-Fbin -m68020 -devpac`. A separate Hunk executable
test compares all 96 bytes, including two relocations and a four-byte addend.
To repeat these checks, follow the [FS-UAE setup](../agents/rules/fs-uae.md)
with the `native_template_fields_fs_uae` test filter, `--ignored` and the
64 KiB stack setting above. The test builds the native image by default.
Run `cargo test --locked -p asm --lib native_template_fields_rust_oracles`
for the core Desktop cases alone.

Both editions run that example with `.syntax mot` at the top. A selected
`.use compat.mot (DC.W)`, an alias or a wildcard can also expose a dotted
statement from another physical file. Dot directives such as `.byte` stay
distinct from bare statement names.

### How the native adapter runs

The [reader](../native/motorola68000/amigaos/assembler/source/acquisition_reader.i)
stores the physical profile with captured lines. The template store carries
the definition profile into replay. The [translation step](../native/motorola68000/amigaos/packages/source_translation.asm)
runs on a physical line before tokenization. Its scratch buffer is allocated
on demand. A legacy macro becomes a segment so that its labels keep their
caller-visible meaning. A bare call binds during replay after active includes
have supplied their definitions. The captured record stays immutable.
A [package adapter](../native/motorola68000/amigaos/packages/source_import.asm)
requests a named import through ordinary module discovery and checks the
active capsule and selected overload. It uses the native incremental digest
to detect changes in the supplied module from `.module` through EOF,
normalizing line endings. This check detects drift between revisions.
The resolved build profile is part of the incremental key and the physical
source files remain dependencies. In the warm-cache test the first `mot`
build creates the imported object and the second reuses it. Switching only
the default to `opforge` rejects the unmarked dependency at its Motorola
banner and leaves no output.

With the [FS-UAE setup](../agents/rules/fs-uae.md) and 64 KiB stack, run
`cargo test --locked -p asm --lib native_source_profile -- --ignored --test-threads=1`
and `cargo test --locked -p asm --lib native_syntax_cli -- --ignored --test-threads=1`.
For the macro, conditional, SDK and operand cases run
`cargo test --locked -p asm --lib -- native_devpac_fs_uae native_mot_ --ignored --test-threads=1`.
The [provider and adapter cases](../crates/opforge-asm/src/tests/native_source_profile.rs)
and [CLI cases](../crates/opforge-asm/src/tests/native_syntax_cli.rs) compare
fresh guest output and rejections against Desktop. Omit `--ignored` to run
the Desktop checks alone.

### Reproduce the AmigaOS comparison

Follow the [FS-UAE setup](../agents/rules/fs-uae.md) with a 64 KiB stack.
Use the external paths from the [ApolloDemo check](#apollodemo-field-check).

```sh
cargo build --locked --profile test -p cli
python3 -B tools/check_apollodemo.py \
  --project "$APOLLO/Projects/ApolloDemo" --opforge target/debug/opforge \
  --vasm "$VASM" --sdk "$SDK" --toolchain "$PREFIX" --fs-uae
```

The [guest tests](../crates/opforge-asm/src/tests/native_devpac.rs) require
fresh FS-UAE completion and compare each complete object against Desktop.
With the external toolchain, the checker compares code and exported offsets
with the patched vasm objects, then substitutes each captured object alone
and all four together in the C build. Every other input object stays
byte-identical. Debug records and padding can differ between assemblers.
The acceptance checks compare the complete linked executable and its four
routine addresses within the same build. Omit `--toolchain "$PREFIX"` to
skip relinking.

All four FS-UAE objects matched Desktop byte for byte. Each exported its
entry at offset zero. The padded CODE and linker-visible records matched
patched vasm. The original C build produced the same 60,460 bytes after
each individual replacement and with all four guest objects together.

| Original source | Guest object bytes | CODE bytes including padding | Linked text offset |
|---|---:|---:|---:|
| `ApolloWaitVBL.s` | 100 | 20 | `$94` |
| `ApolloCPUDelay.s` | 108 | 28 | `$00` |
| `ApolloEndianSwap8.s` | 144 | 56 | `$1C` |
| `ApolloTakeOver.s` | 252 | 64 | `$54` |

The separate [object controls](../crates/opforge-asm/src/tests/native_hunk_unit.rs)
check 48 implicit CODE cases and 53 named section cases against
hand-derived records and expected rejections. To run both suites, use

```sh
cargo test --locked -p asm --lib -- native_units_fs_uae unit_sections_fs_uae --ignored --test-threads=1
```

The flat copies omit `XDEF` and `XREF`. `TakeOver` uses two SDK vector
headers instead of the original include graph. The guest matched `WaitVBL`
(20 bytes), `CPUDelay` (26), `EndianSwap8` (54), `TakeOver` (64) and the
separate 30-byte SDK layout. The checker extracts 78 pairs of real spellings
from the SDK listing and assigns 156 distinct test values. All 312 bytes
must agree with Desktop, vasm and the expected big-endian sequence. The
full SDK probe uses the 30 live headers selected by the vasm listing. Its
2,741 equates and alignment bytes matched on all three assemblers (10,966
bytes). This check and the original `ApolloTakeOver.s` object comparison
both use the complete include graph. The linked program is not executed.

### Native asset and instruction checks

AmigaOS reads `OPFORGE_SYNTAX`, `OPFORGE_CPU`, `OPFORGE_DEFINES`,
`OPFORGE_MODULE_PATHS` and `OPFORGE_INCLUDE_PATHS` through AmigaDOS.
Separate search roots with a semicolon, as in `Work:modules;SDK:modules`.
Use `--no-env` to skip all five lookups. The same
`mot.i` serves both editions. Keep it beside the root source or use `-M`.

For a large Hunk executable, give `--capture-dir` an existing writable
directory on a disk with room for the input assets, the staged image and
the final file. Avoid a RAM disk on a memory-constrained machine.
The root assembly reads each binary input once and replays its offset and
length. Where Fast RAM permits, it keeps the bytes in 64 KiB blocks,
leaving room for a similarly sized output and 8 MiB of headroom. If a
block cannot be allocated, it moves the bytes already read to scratch
and continues there. An 8 MiB machine uses disk from the start.
During emission a read within one resident block can use the original
bytes directly. Disk reads and reads spanning blocks use a 16 KiB
scratch buffer.
Initialized Hunk payloads larger than 1 MiB use paged storage, which
can also fall back to disk. The writer combines headers, payloads, padding
and relocations into consecutive writes starting at file offset zero.
With 132 KiB of extra Fast RAM above the payload and reserve it writes
128 KiB at a time, followed by any remaining bytes. With 36 KiB extra
it uses 32 KiB writes. Both sizes leave 4 KiB of scratch space for
short or odd-aligned ranges. The underlying pages stay at 32 KiB.
With less memory the writer tries one 32 KiB page without packing,
then falls back to a 4 KiB buffer. Large outputs currently
exclude listings, simultaneous flat output and archive linking.
Prepared source records still have a 3 MiB limit.

In Motorola mode a quoted directory assign such as
`INCDIR "Drive:Project/"` enables lookup in explicit `-I` roots for that
file. Supply the actual asset directory. Use one declaration and keep
each requested path unambiguous. The assign itself is never executed.

With `--cpu 68080 --syntax mot --syntax-optimizations vasm-speed`, the
[operand probes](../crates/opforge-asm/src/tests/native_mot_operands.rs)
cover short and extended branches, checked immediate choices and local
labels. The [Hunk probes](../crates/opforge-asm/src/tests/native_hunk_unit.rs)
check section order, memory flags, relocation addends and a paged output
larger than 8 MiB. The [external project test](../crates/opforge-asm/src/tests/native_invaders_project.rs)
requires `OPFORGE_INVADERS_PROJECT` pointing to the project root and the
FS-UAE settings in [the comparison instructions](#reproduce-the-amigaos-comparison).
It checks the complete release executable against a fresh Desktop assembly.
The separate START-to-DONE time measures the guest command as observed
by the host. It excludes boot, staging and the Desktop comparison.

For a clean comparison, run the emulator alone, keep its CPU and memory
profile fixed and use fresh build and scratch directories. Compare the
same source and flags on both revisions. Check the full Hunk before
comparing times. For a self-build, record the cold rebuilt count and
confirm zero reused objects. Report a warm run separately. A Desktop
cross-build and an AmigaOS self-build measure different work.

Run each case separately with a fresh guest workspace. The optional
second case needs your own converted release source with an explicit
`.output "out.bin", format=hunk, sections=...` naming the actual sections
in order. Use paths relative to the assets include root. It assembles the
translation in opForge syntax on both editions and checks both files
against the original Desktop Motorola build. The release timing experiment
resolved active conditions and made branch widths and PC-relative
operands explicit. It does not imply that the migration script handles
all of those decisions or preserves other build variants.

```sh
export OPFORGE_INVADERS_PROJECT="$INVADERS"
cargo test --locked -p asm --lib native_invaders_project_fs_uae -- --ignored --nocapture --test-threads=1
export OPFORGE_INVADERS_CONVERTED="$CONVERTED_RELEASE"
cargo test --locked -p asm --lib native_invaders_converted_fs_uae -- --ignored --nocapture --test-threads=1
```

### Remaining native profile work

Choose one object output per assembly. With Motorola `SECTION` switching,
an unqualified Hunk selection keeps the opening CODE and appends concrete
sections in declaration order. The opening CODE uses one of 32 slots.
For an explicit selection list up to 32 concrete sections in source.
Keep debug options, logical mappings and `.linklib` off the object path.
Keep the Apollo linker for external references. The 16-bit case is
limited to the verified address-register library call.

Use explicit labels with colons and indent zero-argument dot-template
calls to distinguish them from column-one local labels. AmigaOS retains
up to 64 distinct referenced boundary spellings per global label. Keep
CPU switches outside conditional groups when selecting speed forms.

## Reproduce the comparison

This experimental work started from main at `632b4d8e0b1e1518d4656fc06ec7ed97100761b3`.

```sh
python3 -B tools/check_mot_project.py target/debug/opforge
python3 -B tools/check_mot_project.py target/debug/opforge --vasm "$(command -v vasmm68k_mot)"
python3 -B -m unittest discover -s tools -p 'test_mot*.py'
python3 -B -m unittest discover -s tools -p 'test_statement_expansion.py'
```

The second command is optional. It checks an external vasm 1.8g, Motorola syntax
3.13, SHA-256 `f9b30ed3c4bb7e0714da67bb3900e6536a5aec0fa1d8c45bd610e56db9b4fb32`,
using `-Fbin -m68000 -o FILE -L LIST main.asm` with and without `-devpac` in temporary
fixture copies. The opForge builds use `--no-env --cpu 68000 --fill ab`.
The checker also runs the [module example](#using-the-compatibility-module)
against the same body without opForge module declarations in vasm.
The guarded data fixture emits `01 00 03 00 12 34 89 ab cd ef ab cd ab cd
fe dc ba 98 fe dc ba 98 02` with `table=4`, `copies=10` and `after=22`.
A paired word and long fixture checks `after=12`. The longer list fixture
starts with the six-byte string example, then sixteen words at `words=6`
and three longs, giving `after=50`. The named string check verifies
`INTName=1` and `after=19`. The signed and forward-reference fixture
combines omitted `DCB.B` values with `DS.W` and emits
`ff 10 ff fe 00 0e 00 00 00 10 00 00 00 00 00 00 03` with `first=0`,
`words=2` and `after=16`. A positional macro inside `IFEQ` and `REPT`
emits `07 07 09` with `finished=2`.

The [fixture](../crates/opforge-cli/tests/mot/main.asm) contributes two initial
bytes, one middle byte, one leaf byte and two final bytes. Expect
`12 34 56 78 9a bc` and offsets `start=0`, `middle=2`, `leaf=3`, `last=4`.
The check converts one temporary file per step and repeats the last build with
the built-in default.

The [string and padding fixture](../crates/opforge-cli/tests/mot_strings/main.asm)
starts with 15 bytes. Padding advances the next label to offset 16, the second
alignment emits nothing at 18, and a final zero follows the last character.
Expect `41 2c 42 3b 43 20 2a 20 44 00 78 3b 2a 2c ff 00 01 02 5a 00` with
`msg=0`, `base=16` and `last=18`. The checker uses distinct output files for
each assembler and step, and checks the converted source for idempotence.
