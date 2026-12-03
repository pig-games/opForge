# opForge Reference Manual

This document describes the opForge assembler language, directives, and tooling.
It covers the shared source language and explicitly identifies differences
between the Rust CLI and Native AmigaOS CLI. The target release is
`v1.0.0-beta.1`; Native uses the [matching BS53 executable and packages](#native-amigaos-cli).

- [Introduction and quick starts](#1-introduction)
- [Expressions and data types](#2-expressions-and-data-types)
- [Source, layout, and output](#3-compiler-directives)
- [Data and text](#data-and-text)
- [Control flow, structures, and scope](#control-flow-structures-and-scope)
- [Modules and targets](#modules-and-targets)
- [Macros and statement patterns](#4-pseudo-instructions)
- [Command-line options](#5-command-line-options)
- [Messages and listings](#6-messages)
- [Quick reference](#7-appendix-quick-reference)
- [AmigaOS Hunk relocations](#8-appendix-amigaos-hunk-relocations)

## 1. Introduction

opForge is a two-pass, multi-CPU assembler. It currently ships builtin support
for:

- Intel 8080 family processors: `8080` alias, `8085`, and `z80`
- MOS 6502 family processors: `6502`, `65c02`, `65816`, and `45gs02`
- Motorola 6800 family processors: `6809` and `hd6309`
- Motorola 68000 family processors: `68000`, `68010`, `68020`, `68030`,
  `68040`, and `68080`, with the corresponding `m68000`/`mc68000` through
  `m68080`/`mc68080` aliases
- RISC-V 32-bit integer instructions (RV32I and RV32M) under `rv32i`

Optional FPU/coprocessor support is available for the Motorola 68000 family
via the `.fpu` directive (`68881`, `68882`, `68040`, `68080`), and Apollo
AMMX extensions are available on `68080` via `.apollo`.

It supports:

- Dot-prefixed directives and conditionals.
- A 64tass-inspired expression syntax (operators, precedence, ternary).
- Preprocessor directives for includes and conditional compilation.
- Macro expansion with `.macro` and `.segment`.
- Optional listing, Intel HEX, Motorola S-record, AmigaOS Hunk executable,
  and binary outputs.

See [Target CPU](#311-target-cpu) for CPU IDs, aliases, and selection rules.

RV32IM accepts `x0` through `x31` and the standard ABI register names.
Loads, stores, and `jalr` accept `(offset, base)` or `(base)` for a zero
offset. Conditional branches and `jal` take signed, even byte displacements.
`fence` takes two numeric masks in the range 0 through 15. See the
[RISC-V examples](../examples/riscv32/) for instruction forms. The Rust and
native packages share messages for malformed instruction operands, unsupported
mnemonics, and out-of-range or misaligned values. Native reports include the
source path and line in the AmigaOS diagnostic format.

### 1.1 Quick starts

Save this complete source as `hello.asm`:

```asm
.cpu 6502
.org $1000
.byte $a9, $01, $60
```

**Rust** (in the opForge checkout; place `hello.asm` at its root):

```sh
cargo build --locked --release -p cli --bin opforge
target/release/opforge --bin hello.bin hello.asm
```

**Native AmigaOS** (after installing the paired executable and `cpu-support/`
tree; run from the directory containing `hello.asm`):

```text
opforge hello.asm --bin hello.bin
```

Both commands assemble for the selected 6502 target and write the three bytes
`a9 01 60` to `hello.bin`.

### 1.2 Usage tips

- Directives, preprocessor directives, and conditionals are dot-prefixed
  (`.org`, `.if`, `.ifdef`).
- `#` prefixes immediate operands (for example `LDA #$10`).
- Macro invocation is dot-prefixed (for example `.COPY src,dst`).
- Dot-prefixed statement names belong to shared directive or macro/segment
  handling, never CPU instruction selection. Unresolved dot names are errors.
- Labels may end with `:` or omit it.
- The program counter can be set with `* = expr` or `.org expr`.
- The Rust CLI writes artifacts only when an output is explicitly requested.
  With no output request, it validates the assembly and writes no artifact;
  this applies to single and multiple inputs. `-o` supplies a base name for
  requested outputs whose filenames are omitted, but does not request output
  by itself. The shared library's default output policy is unchanged.

## 2. Expressions and data types

### 2.1 Integers

Integer literals are supported in several formats:
- Decimal: `123`
- Hex: `$1234` or `1234h`
- Binary: `%1010` or `1010b`
- Octal: `17o` or `17q`

Underscores are allowed for readability (`$12_34`).

`$` evaluates to the current address.

### 2.2 Strings and escapes

Strings are quoted with `'` or `"` and are usable in data directives:

```
.byte "HELLO", 0
```

String bytes are encoded using the active text encoding (default `ascii`).
Use `.encoding` or `.enc` to switch encodings, and
`.encode`/`.cdef`/`.tdef`/`.edef` to define custom encodings in-source.

Strings accept the following escape sequences:

```
\n  \r  \t  \0  \xHH
```

Any other escape sequence inserts the escaped character as-is.

A complete compile-time string example:

```asm
.cpu 6502
.org $1000
fields = .split("AB,CD", ",")
first = fields[0]
.byte first[1]
.if first == "AB"
    .text first
.endif
.null fields[1]
```

This emits hexadecimal `42 41 42 43 44 00`: the indexed byte `B`, the
two bytes of `AB` selected by the comparison, and the zero-terminated `CD`.

### 2.3 Booleans

Logical operators treat non-zero as true. Logical operators return `0` or `1`.

### 2.4 Symbols

Symbols are names bound to values. A symbol can be defined by a label
(current address) or an assignment.

### 2.5 Expressions

Expressions are used in directives and operands. Directive expression grammar is
independent of the selected CPU: parentheses group expressions, while target
addressing forms such as `(a0)+` belong to instruction operands. Data operands
continue to accept an immediate marker, for example `.byte #1`.

Unary `<` and `>` select the low or high byte of a value:

```
<($1234+1)
>($1234+1)
```

Safety rules:
- Division/modulo by zero reports a diagnostic error.
- Shift counts are bounded during evaluation.
- A string used as a number must encode to one or two bytes. Two bytes form a big-endian integer.
- Expression evaluation enforces a maximum recursion depth.

### 2.6 Expression operators

Operators listed from highest to lowest precedence:

Use this table when an expression mixes arithmetic, concatenation, shifts, and
the ternary operator. When in doubt, add parentheses rather than relying on the
reader to reconstruct precedence from memory.

| Precedence | Operators | Description |
|------------|-----------|-------------|
| 1 (highest) | `**` | exponentiation (right-associative) |
| 2 | `!` `~` `<` `>` | unary: logical NOT, bitwise NOT, low byte, high byte |
| 3 | `*` `/` `%` | multiplication, division, modulo |
| 4 | `+` `-` | addition, subtraction |
| 5 | `..` | concatenation |
| 6 | `<<` `>>` | bitwise shift left, shift right |
| 7 | `<` `<=` `>` `>=` | relational comparison |
| 8 | `==` `!=` `<>` | equality, inequality |
| 9 | `&` | bitwise AND |
| 10 | `^` | bitwise XOR |
| 11 | `\|` | bitwise OR |
| 12 | `&&` `^^` | logical AND, logical XOR |
| 13 | `\|\|` | logical OR |
| 14 (lowest) | `?:` | ternary conditional |

### 2.7 Conditional operator

The ternary operator `?:` is supported with standard precedence rules:

```
flag ? value_if_true : value_if_false
```

The condition must have a scalar value (including a record's default value).
Zero selects the false arm; any nonzero signed 64-bit value selects the true arm.
The selected value retains its shape, members and relocation identity.

Both arms are evaluated before selection. An error or unresolved symbol in the
unchosen arm still prevents successful evaluation; this operator does not
short-circuit expression evaluation.

### 2.8 Compound values

opForge supports compile-time compound values in expressions:

These forms let source stay declarative when you want to build small tables,
walk ranges, or carry typed field data through expressions rather than
flattening everything into scalar constants.

- Ranges: `start..end`, `start..=end`, optional step `:step`.
- Lists: `{expr, expr, ...}`.
- Indexing: `value[n]` for ranges, lists, and strings. Indices start at zero.
- Member access: `value.field` when a struct type is associated with the value.
- Typed struct literals: `TypeName { field: expr, ... }`.
- Builtin length: `.len(expr)` for ranges, lists, and strings.
- Literal splitting: `.split(text, separator)` returns a list of strings.

List elements must have a scalar projection: numbers, addresses and retained
loop records are supported; nested lists or ranges as list elements are rejected,
including temporary list expressions. Indexing preserves a retained record's
members and an address's section identity. Iterating a list instead binds each
element's signed 64-bit scalar projection, without members or relocation identity.
Lists produced by `.split` retain their string elements. To iterate over these
strings, loop over the indices and read each field with `parts[i]`.

Strings can be stored in compile-time symbols. `.len` counts decoded bytes, string
indexing returns a byte value, and `==` and `!=` compare strings byte-for-byte.
`.split` uses a literal nonempty separator and preserves leading, repeated and
trailing empty fields. A string with no separator occurrences produces one field,
including when the input is empty. Text encoding is applied when emitting a string.

```asm
parts = .split("LIBS:dos.library", ":")
.if parts[0] == "LIBS"
    .null parts[1]
.endif
```

Dotted-name resolution order is:
1. exact dotted symbol lookup in the normal symbol namespace/scope;
2. typed member fallback (`base.field`) when no exact dotted symbol exists and `base` is struct-typed.

Examples:

```
vals = {1, 2, 3}
.byte vals[1]
.byte .len(0..=6:2)
```

Still planned (not implemented yet): bit strings, floating-point values,
tuples, code blocks, and type values.

## 3. Compiler directives

### 3.1 Assembling source

```
.include "file"
.incbin "file"
```

Notes:
- An active `.include` supplies source to the current module. It can also
  introduce a complete sibling module or a module-scope `.use` directive.
- Includes inside assembly conditionals, repetitions,
  macros, segments and statements only when reached on an active path. Unused
  definitions and zero-iteration loops do not require their included files to
  exist. Included constants and templates become available to subsequent lines;
  template filename parameters are substituted before acquisition, and relative
  paths use the template definition's directory.
- A complete `.module` and `.endmodule` block discovered in an executed
  include is scheduled as a sibling. After the block, the remaining included
  lines execute in the caller's module. A selected `.use` in those lines
  belongs to the caller and uses the ordinary module search and import rules.
  Discovery repeats when an active include adds to the graph. Later preparation
  must confirm the selected graph before assembly can emit output.
  An acquired `.use` evaluates its `with (...)` parameters when it executes.
  Earlier definitions in the included file are visible, and later assignments
  leave the provider's captured parameter values intact.
- Conditions controlling deferred acquisition need known values. An unresolved
  guard is diagnosed before the assembler opens the file. Keep both boundaries
  of a repetition or an included module together in one source stream.
- **Native acquisition:** Named, counted, and iterable loops can acquire files
  when their collection or count, guard, and path are known at acquisition.
  In a flat source stream, direct file actions in `.if`/`.elseif`, reached
  `.match` arms, and supported `.while` bodies can also use the current PC and
  finalized labels from the executed prefix. For placed sections, a supported
  guard must give the same answer with section offsets and placed addresses.
  Native diagnoses unavailable operands rather than opening a file speculatively;
  an unselected arm leaves its file unopened. See the [Native frontend
  boundary](plans/compact-frontend-vm-boundary.md) for precise support limits.
- `.incbin` includes the raw bytes of a binary file at the current program counter.
- Binary files are loaded only for active `.incbin` statements, including expanded
  macros or segments. An inactive conditional or an unused definition does not
  require its binary file to exist. Relative paths in a definition use that
  definition's source-file directory; bytes are reused across assembly passes.
- Include resolution is constrained to the including-file directory and explicit `-I/--include-path` roots.
- Absolute include paths and parent-relative traversals are accepted only when they
  resolve inside those allowed roots.

### 3.2 Program counter and alignment

```
.org $1000
* = $2000
.align 16
```

- `.org` and `* =` set the program counter to the given address.
- `.align` pads the current emission target to a boundary.
- Both `.org` and `.align` apply to the current emission target (global or
  section-local).

### 3.3 Sections, regions, and placement

This is the part of the assembler that separates "where bytes are emitted"
from "where bytes finally land". In small sources the distinction can be
invisible, but once you have multiple output sections or Hunk memory classes it
becomes the main layout tool.

A typical flow looks like this:

```
.region ram, $1000, $10ff, align=16
.section data, kind=data, align=2, region=ram
.section chipdata, kind=data, memory=chip
.endsection
.place data in ram
.pack in ram : code, data
```

The main rules are:
- `.section` selects a named emission target; `.endsection` restores the previous target.
  Section names and `kind=` keywords are separate from expression values: a
  struct named `Data`, including one passed through typed `.use` configuration,
  does not prevent `.section data,kind=data`.
  Names are literal: `left.data` and `right.data` select distinct sections, and
  `data` differs from `main.data` even inside module `main`. Use the complete
  spelling in `.place`, import `map` clauses and output `sections=` lists;
  enclosing namespaces do not prefix section names. Rust and the native assembler
  support these dotted names. Grammar keywords remain bare (`kind=data`, not
  `kind=left.data`).
- `.section` supports `kind=code|data|bss`, `align=<n>`, `region=<name>`, and
  `memory=any|chip|fast|slow`.
- A `.region` declaration uses the address range of the CPU active at that
  line. A preceding `.cpu` switch can change which bounds are valid.
- `.place`/`.pack` assign final section base addresses via regions.
  Placement reserves the completed section size, including later additions
  when the section is reopened or receives mapped module contents. Final
  placement uses the CPU active at the end of the pass. Sizing passes remeasure
  those contributions until placement stabilizes. A region that cannot hold the
  final extent is an error.
  Native `--bin` output from ordinary explicitly placed code/data sections follows
  address order even when declarations and `.place` directives use different
  orders. Gaps between regions use the configured fill byte.
- `.dsection` is not supported and emits an error.
- Sections referenced by non-Hunk `.output` directives must be explicitly placed.
- `memory=` is used by AmigaOS Hunk output. `chip` and `fast` set the Hunk
  allocation flags for the emitted segment; `any` is the default. `slow` is
  accepted as a source-level alias for unconstrained allocation because the
  executable Hunk format has explicit CHIP and FAST bits, but no separate SLOW
  bit.
- For AmigaOS Hunk output, `.region`, `.place`/`.pack`, and `sections=` are
  optional for a simple single-code-hunk source. If no explicit `.section` is
  defined and `.output ..., format=hunk` omits `sections=`, opForge treats the
  flat emitted program bytes as one implicit `code` section. The same implicit
  code-hunk shorthand is used when Hunk output is requested with CLI
  `--hunk [FILE]` and the source has no explicit `.section`.
- `.mapfile` and `.exportsections` may include unplaced sections.

### 3.4 Output directives

Once sections have been emitted and placed, `.output` decides how that layout is
serialized. Most projects only need one or two formats, but the same section
graph can drive raw binaries, PRGs, S-records, or AmigaOS Hunks.

Common output declarations look like this:

```
.output "build/out.bin", format=bin, sections=code,data
.output "build/image.bin", format=bin, image="$8000..$80ff", fill=$ff, contiguous=false, sections=code,data
.output "build/out.prg", format=prg, sections=code
.output "build/out.srec", format=srec, sections=code
.output "build/tool.hunk", format=hunk
.mapfile "build/out.map", symbols=all
.exportsections dir="build/sections", format=bin, include=bss
```

Supported `format=` values:
- `bin` — raw binary image
- `prg` — Commodore PRG (2-byte little-endian load address prefix)
- `hunk` — AmigaOS executable or runtime-library Hunk format
- `hunklib` — indexed AmigaOS static link archive
- `srec` — Motorola S-record

The format chooses the container; the options around it control how strictly
the placed sections must line up and what metadata is emitted alongside them.

Output mode rules:
- Default output mode is contiguous (`contiguous=true`): selected sections must be adjacent.
- Image output mode (`image=...` + `fill=...`) allows sparse placement within the
  configured span (wide addresses supported).
- PRG output prefixes a 2-byte little-endian load address (`loadaddr=` optional, must fit in 16 bits).
- Hunk output emits AmigaOS executable hunks. With explicit sections,
  `sections=` preserves the emitted Hunk segment order; without explicit
  sections, omitted `sections=` defaults to one code hunk from the flat source
  bytes. The shorthand also works in an implicit module; `.module` and
  `.endmodule` are not required just to declare the Hunk output. For no-frills
  CLI builds, `--cpu 68000 --hunk build/tool.hunk source.asm` can provide the
  target CPU and Hunk output path without requiring `.cpu` or `.output` in the
  source file. Hunk output also honors `.section ..., memory=chip|fast|slow|any`
  for selected sections.

AmigaOS workflows:

- [Build an indexed static archive](#build-a-static-hunk-archive) with `format=hunklib`.
- [Consume a static archive](#consume-a-static-hunk-archive) with `.linklib`.
- [Emit Hunk debug records](#include-hunk-debug-records) with `debug=line` or `debug=full`.
- [Generate an AmigaOS Resident library](#generate-an-amigaos-resident-library) with `prepare=`.
- See [AmigaOS Hunk relocations](#8-appendix-amigaos-hunk-relocations) for symbolic operands.

## Data and text

### 3.5 Data directives

These directives cover the common "put bytes here" cases: scalar values,
encoded text, repeated patterns, and reserved storage.

```
.byte expr[, expr...]
.db expr[, expr...]          ; alias for .byte
dc.b expr[, expr...]         ; 68000-style alias for .byte
.word expr[, expr...]
.dw expr[, expr...]          ; alias for .word
dc.w expr[, expr...]         ; 68000-style alias for .word
.long expr[, expr...]
dc.l expr[, expr...]         ; 68000-style alias for .long
.text string_expr[, string_expr...]
.null string_expr
.ptext "string"
.ds expr
.emit unit, expr[, expr...]  ; unit = byte|word|long or numeric size
.res unit, count             ; BSS-only reservation
.fill unit, count, value     ; repeated data fill
```

The important constraints are:
- `.emit` and `.fill` are data-emitting directives and are not allowed in `kind=bss` sections.
- `.res` is only allowed in `kind=bss` sections.
- For `word`, unit size follows current CPU word size.
- String operands in `.byte`/`.db` are encoded using the active text encoding.
- Scalar `.byte`, `.word` and `.long` operands first retain their low 32 bits.
  `.byte` warns when that value exceeds 255 and still emits its low byte; every
  following operand is processed. `.word` and `.long` retain their low 16 and
  32 bits respectively without a truncation warning. For example,
  `.byte -1,256,3` emits `FF 00 03` with two warnings.
- `.emit` and `.fill` retain their strict unit-fit checks: values outside the
  selected unit's range after low-32-bit scalar conversion are errors rather
  than truncated emissions.
- `.fill` takes a nonnegative count. A count of zero still evaluates the
  repeated value and emits no bytes. For sections selected in Hunk output,
  use a named width such as `word` or a literal unit expression and a
  literal value expression. A computed count is permitted.
- `--Werror` treats warnings as a failure after writing the requested outputs.
- `.text` and `.null` emit evaluated strings using the active text encoding.
- `.null` appends one zero byte and rejects encoded strings that already contain zero.

#### 3.5.1 Text encoding directives

```
.encoding name
.enc name                 ; alias for .encoding
.encode name[, base]
.endencode
.cdef start, end, value
.tdef chars, value[, value...]
.edef pattern, replacement[, replacement...]
```

Built-in encodings:
- `ascii` (default)
- `petscii`

Definition rules:
- `.encode` starts an encoding-definition scope and sets that encoding active.
- Optional `.encode name, base` clones `base` into `name` before applying new definitions.
- `.endencode` closes the scope and restores the previously active encoding.
- `.cdef` maps an inclusive source-byte range to consecutive output bytes.
- `.tdef` maps bytes from a source string:
  - two-operand form (`.tdef "abc", 32`) maps sequentially from the start value
  - multi-value form (`.tdef "abc", 1, 2, 3`) maps explicitly per character
- `.edef` defines escape substitutions evaluated before per-byte character mapping. Longest escape match wins.
- `.cdef`/`.tdef`/`.edef` are only valid inside `.encode ... .endencode`.

Compatibility notes:
- opForge follows 64tass-style encoding-definition directives, but keeps `.byte` string
  operands encoding-aware (no split behavior between `.byte` and `.text`).
- `.null` is strict: if encoded input already contains `0`, assembly fails.

### 3.6 Symbols and assignments

```
WIDTH = 40          ; read-only constant
var1  := 1          ; read/write variable
var2  :?= 5         ; only if undefined
var1  += 1          ; compound assignment
```

Compound assignment operators:

```
+= -= *= /= %= **= |= ^= &= ||= &&= <<= >>= ..= <?= >?= x= .=
```

`.const` and `.var` mirror `=` and `:=` semantics; `.set` is an alias for `.var`.
A declared symbol cannot switch between read-only and mutable ownership, including
when a conditional declaration is first reached on a later assembly pass.
Whitespace before `:=` or `:?=` is optional: `n:=1` is a mutable assignment,
not a label followed by immutable `=`. An ordinary label colon remains supported,
for example `entry: .byte 1`.

Numeric scalar assignments retain their signed expression value. For example,
`n = -17` followed by `n / 7` evaluates to `-2`, and `n % 7` evaluates to `-3`.
Mutable assignments and arithmetic compound updates use the same scalar meaning.
Address labels remain unsigned; `$ffffffff` as a positive constant is distinct
from `-1`. Data and address outputs still apply their existing width rules.

Immutable scalar constants may form forward dependency chains using numeric
literals, symbol references, unary/binary operators and ternary expressions.
The assembler resolves these chains after the initial layout, then refreshes
instruction sizes and label addresses when the corrected values require it.
Cycles are errors, including cycles containing the program counter.

```
MASK = (1 << BITS) - 1
BITS .const WIDTH + 1
WIDTH = 3
      .byte MASK       ; emits 15
```

This dependency step applies to active definitions and preserves their scope and
imports. Definitions involving labels, the program counter, mutable variables,
strings, structured values, indexing, member access or compile-time calls retain
their existing pass/source-order evaluation; they are not general deferred
expressions. An expression that already errors during the initial pass, such as
division by an unresolved zero-valued symbol, still rejects. Forward constants
do not provide a separate pre-evaluation phase for conditional assembly or loops.

For `=`, `:=`, `:?=`, `.const`, `.var`, and `.set`, symbol values may be scalar, list,
or struct-instance values.
Compound assignment operators (`+=`, `-=`, etc.) are scalar-only and reject non-scalar symbols.

## Control flow, structures, and scope

### 3.7 Conditional assembly

```
.if expr
.elseif expr
.else
.endif
```

`.if` and `.elseif` test the full scalar value: zero is false and any nonzero
value is true, including values whose low 32 bits are zero. For example,
`.if $ffffffff+1` selects its branch. Conditional expressions inside inactive
parents, and `.elseif` expressions after an earlier branch wins, are not
evaluated. Syntax and branch structure remain checked: `.else` or `.elseif`
after `.else` is invalid even when its expression would otherwise be skipped.

A label on `.if`, `.elseif`, `.else` or `.endif` names the current address
before that control is evaluated. Its visibility follows the enclosing branch:
an active parent publishes the label even when this control selects no body;
an inactive parent publishes none of its nested control labels. The ordinary
readonly ownership and scope rules apply. Both canonical colonless labels and
explicit-colon labels are accepted:

```asm
opening .if opening == $
    .byte 1
closing .endif
```

#### 3.7.1 Match expressions

```
.match expr
.case expr[, expr...]
    ; body
.case expr
    ; body
.default
    ; body
.endmatch
```

The match expression is evaluated once; the first matching `.case` wins, and
`.default` is used if no case matches. Match and case values compare their low
32 bits: `-1` matches `$ffffffff`, and `$ffffffff+1` matches `0`. Each `.case`
evaluates its expressions in order and stops at its first match. Later `.case`
expressions are not evaluated after a case wins; `.case` after `.default`
remains invalid. The opening `.match` requires exactly one scalar expression.

Labels on `.match`, `.case`, `.default` and `.endmatch` follow the enclosing
activity and current-address rules described above for `.if` controls. Both
colonless and explicit-colon labels are accepted; inactive parents publish no
nested control labels.

Forward immutable selectors and case values participate in guarded loop-layout
replay. The selected case or default arm owns its executed immutable declarations
and repetitions, so an initially provisional choice can resolve to another arm
before emission. Mutable values, labels and iterator-dependent predicates retain
the normal layout-instability checks; they do not certify a changed traversal.

#### 3.7.2 Structured repetition

opForge supports structured loop directives in assembler passes:

```
.for 4
    .byte $ff
.endfor

.for n in {1, 3, 5}
    .byte n
.endfor

.while expr
    ; body
.endwhile
```

Scoped repetition variants create per-iteration repeat scopes:

```
items .bfor i in 0..=2
value .byte i
.endfor

.bwhile expr
    ; body
.endwhile
```

Notes:
- Labels and declarations inside active unscoped `.for`/`.while` bodies are
  rejected, including macro-local declarations produced by expansion. Use
  `.bfor`/`.bwhile` when the body needs local declarations. Inactive bodies and
  zero-iteration loops do not trigger this restriction; nested scoped loops
  retain their own declaration rules.
- Labels on `.endfor`/`.endwhile` are rejected.
- Loop iteration counts must be stable between the accepted sizing traversal and emission.
- An unavailable counted-loop value is provisional, not a known zero. Forward
  immutable counts can resolve during sizing; layout-dependent counts must still
  match the observed traversal on every target CPU.
- Loop execution is guarded by `--max-loop-iterations` (default `65536`, env override
  `OPFORGE_MAX_LOOP_ITERATIONS`).
- Inline iterable range/list expressions are evaluated as full signed assembler
  values, like named snapshots. Scalar iterator elements retain their signed
  64-bit values; the iteration-count limit is independent of element magnitude.
- In iterable `.for` syntax, `in` is a contextual marker and is not globally
  reserved as a name.
- An iterator may use a register spelling, such as `d0` on 68020 or `a` on 6502.
  It supplies the loop value in expressions; instruction register operands keep
  their register meaning. The input collection is evaluated before activating
  the iterator, and any shadowed value is restored after the loop.
- **Native repetition:** Counted and scalar list/range loops, supported
  scoped `.bfor` and `.bwhile` forms, and preparation-known file acquisition
  are subject to bounded layout replay. A scope, configuration or file action
  that is not supported on a deferred path is diagnosed. Later passes must
  agree on traversals and file guards. Full scoped-loop, general forward
  compound-alias, and arbitrary dynamic-owner parity are not claimed.
  See [Native frontend limits](plans/compact-frontend-vm-boundary.md).

Scalar `.for` and `.bfor` counts may refer forward to immutable constants whose
dependencies are independent of labels, the program counter, mutable values and
active loop variables. The assembler resolves their executed definitions, then
performs one checked sizing replay before accepting the loop traversal:

```
.for count
    .byte $12
.endfor
count = base + 1
base .const 1            ; emits two bytes
```

Definitions must have executed during the initial sizing traversal. If the replay
activates a previously skipped constant declaration, assembly rejects rather than
guessing its dependency semantics. Mutable and loop-variable snapshots retain
source-order evaluation; layout-dependent count changes still reject. This
replay does not enable forward `.while` limits or general deferred iterable values.

Loops selected by forward immutable scalar expression guards can also settle
before emission. For example, `.if enabled` around `.bfor item in {1,2}`, followed
by `enabled=1`, emits both iterations. This applies to scalar predicates independent
of labels, the program counter, mutable values and active iterator values. Loop
counts must remain stable once selected, and emission must match the accepted
sizing traversal. It does not enable general compound or layout-dependent guard
convergence. One newly activated branch may introduce scalar immutable
dependency chains used by its forward loop counts. This also works alongside an unrelated
forward-count replay. Declarations exposed only by an additional count expansion,
and new forward guards needing another branch activation, remain unsupported.
The native path has focused 68020/6502 package coverage for selected
branch-local scalar constants, dependency chains and nested forward counts. Only
selected declarations claim ownership: inactive alternatives do not evaluate missing
values, while duplicate active immutable definitions reject.

Initially unresolved guards require sizing verification before emission on every
target. Readonly definitions, including labels, that disappear from the final
sizing traversal are unavailable; earlier provisional addresses cannot keep them
visible. Incoming configuration symbols and retained schema metadata keep their
independent lifetimes.

A `.match` selector can use the difference between two labels, including a
forward label whose address settles during sizing. For example, `.match later-start`
can select `.case 1` when both arms emit one byte between `start` and `later`.
A label-dependent match still requires the same loop traversal during replay.

An immutable list or range selected by a certified forward scalar guard can also
change the count of a following iterable `.for` or `.bfor`, including after
`.endif`. Source-order aliases preserve this proof:

```
.if enabled
    items = {2,4}
.else
    items = {6}
.endif
saved = items
enabled = 1
.for item in saved
    .byte item             ; emits 2,4
.endfor
```

This permits one checked sizing retry. Dependencies must have immutable owners
already executed in that retry; mutable snapshots, labels, the program counter
and active iterator values cannot authorize a count change. Nested literal loops
follow the corrected parent extent, but newly count-expanded definitions remain
restricted. It does not enable general forward compound values or additional
guard activation chains.

### 3.8 Struct definitions

Struct definitions declare field offsets and total size:

```
Point .struct
x .byte ?
y .byte ?
.endstruct
```

Generated symbols:
- `Point`: struct size in bytes.
- `Point.x`, `Point.y`: field offsets.

When a labeled `.bfor` has inferred/annotated struct layout, indexed member access is available:

```
points .bfor i in 0..=1
x .byte i
y .byte i + 10
.endfor

.word points[1].x
.word points[1].y
```

Typed struct literal instances can be assigned to symbols:

```
Point .struct
x .byte ?
y .byte ?
.endstruct

p0 .const Point { x: 24, y: 50 }
p1 .var   Point { x: 40, y: 60 }
.byte p0.x, p1.y
p1 .set Point { x: 41, y: 61 }
```

Struct literal validation rules:
- struct type must exist;
- fields must be declared on the struct type;
- all fields must appear exactly once (no missing or duplicate fields).

Field names are case-insensitive; their order in a literal is unrestricted.
Instances retain their values when copied to another symbol. Instances are not
implicit numbers and do not support `.len`. Scalar directives can use an original
struct name as its byte size (for example, `.byte Point`). Assignments preserve
the type; typed aliases and compound expressions do not implicitly convert it
to a number. Derive numeric extents from field offsets when size arithmetic is
needed.

Member resolution keeps a unified namespace:
- exact dotted symbols are resolved first;
- typed member access fallback is applied only when no exact dotted symbol exists.

Reference example:
[examples/struct_literal_instance_basic.asm](../examples/opcore/struct_literal_instance_basic.asm)

### 3.9 Scopes

Scopes provide symbol namespacing and are introduced by `.block` or `.namespace`.
Both create hierarchical namespaces where symbols are qualified by their
enclosing scope names, but they differ in naming requirements.

#### `.block` — Named or anonymous scopes

`.block` creates a scope that can be either named (via a label) or anonymous:

```
; Named block (label becomes the scope name)
OUTER .block
VAL   .const 5
.endblock

; Anonymous block (internal name like __scope1)
      .block
LOCAL .const 3
      .endblock
```

Closed with `.endblock` or `.bend` (alias).

Use `.block` when you want local symbols that don't pollute the outer namespace,
or when you need a named container for organizing related symbols.

#### `.namespace` — Always-named scopes

`.namespace` creates a named scope and always requires a name, specified either
as an operand or via a label:

```
; Name as operand
        .namespace outer
        .namespace inner
VAL     .const 9
        .endn           ; or .endnamespace
        .endnamespace

; Name via label
utils   .namespace
helper  .const 1
        .endn
```

Closed with `.endn` or `.endnamespace`.

Use `.namespace` when you specifically want to organize symbols into a named
hierarchy, similar to namespaces in other languages.

#### Nesting and qualified access

Both `.block` and `.namespace` can be nested and mixed:

```
OUTER .block
INNER .block
VAL   .const 5
.endblock
.endblock

        .word OUTER.INNER.VAL   ; qualified access from outside
```

#### Symbol resolution

Symbol lookup searches in this order:
1. Current scope
2. Parent scopes (innermost to outermost)
3. Global scope

Inner scope symbols shadow outer symbols with the same name:

Forward scalar references obey this rule too: a local definition later in the
block takes precedence over an already-defined outer symbol. Dotted paths also
search relative to the current and parent scopes before the global spelling.
For example, `OUTER.INNER.VAL` inside module `app` can resolve to
`app.OUTER.INNER.VAL`; the fully qualified spelling remains usable. Imported
aliases and full imported module paths select the imported binding first, even
if a local scope has the same name. Missing, private or ambiguous imported targets
do not fall back to a local binding. Blocks and namespaces must be closed before
`.end` or the end of the source; an unfinished scope is an error.

The native assembler retains its 255-byte qualified declaration-name limit. A
longer speculative lookup candidate does not prevent a reference from finding a
shorter enclosing declaration. Bare references, compound-member bases and shared
closing directives remain usable inside a namespace near that limit.

```
VAL    .const 1         ; global

SCOPE  .block
VAL    .const 2         ; shadows global VAL
       .word VAL        ; resolves to 2 (SCOPE.VAL)
       .endblock

       .word VAL        ; resolves to 1 (global)
       .word SCOPE.VAL  ; explicitly access inner (2)
```

#### Scope type matching

Scope closers must match their openers:
- `.endblock`/`.bend` must close a `.block`
- `.endn`/`.endnamespace` must close a `.namespace`

Mismatched closers produce an error:

```
SCOPE .block
      .endnamespace     ; ERROR: opened by .block
```

Examples in the repo:
- [examples/scopes.asm](../examples/opcore/scopes.asm)
- [examples/scopes_namespace.asm](../examples/opcore/scopes_namespace.asm)

## Modules and targets

### 3.10 Modules and metadata

Modules define semantic scopes and imports; `.use` loads dependencies by module-id:

```
.module app.main
    .use util.math
    .pub
sum .const 0
.endmodule
```

Root-module metadata controls output naming:

```
.module main
    .meta
        .name "Demo Project"
        .version "1.0.0"
        .output
            .name "demo"
            .list
            .hex "demo-hex"
            .bin "0000:ffff"
            .fill "ff"
            .z80
                .name "demo-z80"
                .bin "0000:7fff"
                .fill "00"
            .endz80
        .endoutput
    .endmeta
    .meta.output.name "demo"
    .meta.output.z80.name "demo-z80"
.endmodule
```

Inside a `.meta` block, `.name` sets the metadata name. Inside an `.output`
block (or `.meta.output.*` inline), `.name` sets the output base name.
Use the metadata forms of `.list`, `.hex`, `.bin` and `.fill` inside
`.output` blocks or as `.meta.output.*` inline directives.
Metadata BIN and Intel HEX include bytes emitted outside sections and
initialized bytes from placed sections. BIN ranges use placed addresses and
fill gaps with the configured byte. Intel HEX writes records at the addresses
of initialized bytes. A source can also request a Hunk file with its own
section selection in the same assembly.
Metadata, output and target blocks must be closed before the source pass ends.
Metadata directives in inactive conditional branches do not change configuration.

`.use` forms (module scope only):

```
.use util.math
.use util.math as M
.use util.math (add16, sub16 as sub)
.use util.math (*)
.use util.math (add16) as M
.use util.math map { code -> app_code }
.use util.math (add16) as M map { code -> app_code }
.use util.math with (FEATURE=1, COUNT=2)
.use util.math with (INPUTS={2,4,6}, WINDOW=3..=9:3)
```

Notes:
- `.use` must appear **inside a module** and **at module scope**.
- Bare non-selective imports receive an implicit namespace qualifier from the
  final module-id segment. For example, `.use library.engine` lets code
  reference `engine.sessionPass`.
- `as <qualifier>` binds an explicit namespace qualifier. Qualified references
  can then be used in operands, for example `jsr engine.sessionPass`.
- Qualifiers also apply to compound member bases: `.use catalog.deep as d`
  permits `d.SAVED.value` when `SAVED` is a public struct instance. A matching
  first-component qualifier takes precedence over full module-path matching.
  A local declaration with the alias spelling does not replace that imported
  target, even for a forward member reference or constant snapshot. A missing
  or private imported target cannot fall back to a similarly named local value.
  Without one, multiple matching imported module paths are ambiguous; importing
  both an ancestor and descendant does not imply a longest-prefix rule.
- Public macros can be called through an ordinary module import: `.use library
  as lib` permits `.lib.EMIT 13`; `.use library` permits `.library.EMIT 13`.
  Direct native calls need no selected import to load the macro first; private
  exports remain inaccessible. A native call expanded from another macro still
  requires that imported definition to have been loaded before expansion, for
  example by a selected import.
- Direct selective imports without a module qualifier import names into the
  current module scope, and may use per-item aliases: `.use util.math (add16 as
  add)`.
  Public macro, segment and statement exports use these selected names too;
  macro/segment defaults remain attached to the imported definition. An aliased
  selection does not additionally import its original unqualified name.
- `(*)` makes all public names directly available. Importing or selecting a
  name does not by itself include its `.block`; a reference from retained code
  or data to the block (or a label within it) makes that imported block live.
- Selective imports with a module qualifier keep the names qualified. In
  `.use util.math (add16) as M`, `M.add16` is available and `add16` is not
  directly imported. The same reference-driven block rule applies.
- `with (NAME=expression, ...)` evaluates each value in the importing module at
  the `.use` site. Numeric literals, earlier module-scope values and incoming
  parameters are available; forward or assembly-time values are errors. Mutable
  values include preceding compound updates such as `+=` and are snapshotted
  at that site, so later replacements do not alter the imported value. Each
  parameter becomes a private constant in the imported module. Repeated imports of one
  module must agree on their complete values.
  Rust supports scalar, string, flat-list, range, struct type and struct-instance
  values at this graph boundary. Struct parameters
  preserve the declaring module's nominal type identity and field geometry;
  an incoming type or its alias can construct instances in the dependency.
  A schema must have known field sizes and conditional choices when passed.
  Schemas and value declarations inside runtime loop bodies are unavailable
  during preparation; values potentially changed by those bodies cannot supply
  later parameters. Earlier read-only snapshots remain available.
  Earlier instances and their members can also supply parameters. Preparation
  carries captured values directly into assembly, so dependency ordering does
  not require the caller's type declaration to have assembled first. Generated
  parameter assignment lines no longer appear in source listings.
  The native path has focused matching coverage for scalar,
  flat-list and range values, `.len`, indexing, `.var`/`.set` snapshots and
  forwarding through imported modules, including two-module forwarding and
  repeated equal imports. Native struct configuration now captures available
  schemas through shared struct handling and transports types and instances
  through numeric parameter arenas. Focused coverage includes aliases, members,
  forwarding, snapshots and retained blocks. Native now retains top-level forward
  `.if` guards and unresolved `.elseif` arms following known false arms for
  shared numeric replay, including selected mutable replacements and updates.
  Earlier read-only snapshots remain independent. Preparation-only
  declarations and scope changes inside such retained branches remain restricted;
  values potentially changed by an unavailable guard cannot supply configuration.
  Native iterable `.for` has focused coverage, including imported-name shadowing,
  qualified-reference preservation and nested restoration on both packages.
  Wide numeric literal packing remains limited. These focused checks do not
  establish complete module or assembler-language parity.
- A `map { logical -> concrete }` clause maps logical sections declared by the
  imported module into concrete sections in the importing/root module. Map
  clauses require a namespace binding, so `.use util.math (add16) map { ... }`
  is rejected unless `as <qualifier>` is present.
- `.pub/.priv` visibility is enforced for runtime symbols
  (labels/constants/vars). Qualified references to private symbols are errors.
  Macro/segment exports are not filtered by `.use`.

Reusable modules may declare logical sections:

```
.module library.engine
.pub
.section code, kind=code, logical
sessionPass:
    rts
.endsection
.endmodule
```

Root modules map reachable logical sections into concrete output sections:

```
.module main
.cpu 68000
.use library.engine as engine map {
    code -> app_code
}
.section app_code, kind=code
.endsection
start:
    jsr engine.sessionPass
.endmodule
```

Availability and executable inclusion are separate. A module made available by
`.use` can expose public symbols for resolution, but integrated executable output
selects named `.block` units from selected roots, qualified references to a block
entry or an internal label, and their recursively referenced dependencies.
For `format=hunk` with an explicit `sections=` list, when the first listed
section is code, it supplies the AmigaOS process entry. A named block at its
first address is an output root even when no source statement names its label.
Ordinary labels and nested named blocks do not divide an enclosing block.
An unlabeled macro call creates a lexical scope rather than a selectable address
block: named blocks inside it remain part of the enclosing content, including in
imported modules. A labeled call remains a selectable block. Segment expansion
does not add a macro scope. Code and data outside named blocks remain in the
mapped section; a logical section without named blocks is retained as a whole
once reached. Public exports that are not selected
or referenced remain available for resolution, but their named blocks are omitted
from mapped output. Placement resolves addresses before encoding mapped material,
including address-bearing data and branches. Flat machine-code outputs store
resolved absolute addresses. Relocatable Hunk output stores section-relative
addends with relocation records for the loader. A source can request flat and
Hunk artifacts together in either order. Each artifact uses its own address
representation. At the root/composition module boundary, reachable logical
sections default-map to same-name concrete sections
when the concrete section exists and has a compatible kind. Use an explicit map
entry when section names differ, when routing dependencies from one reusable
module to another, or when you want to route the imported material elsewhere.

Placement reserves reachable mapped bytes after the concrete section's own
content before placing later sections. Pruned blocks consume no region space;
region capacity and alignment checks apply to the combined extent.

The native assembler uses the same indexed geometry for placed sections, BSS,
mapped fragments and Hunk output. Placed flat sections support alignment, and
sizing replays discard provisional larger mapped extents before placing later
sections. Native flat output still requires the selected initialized payloads to
be contiguous in their stored order; Hunk output supports independent
serialization order. These focused layout checks do not establish complete
native language parity; see the
[native qualification status](plans/native-structural-evolution.md).

Each logical section currently has one concrete target per assembly. Distinct
logical sections cannot yet share a mapped target; these cases report an error
instead of emitting overlapping addresses.

#### Build a static Hunk archive

`.output` supports integrated executable payloads for `bin`, `prg`, and
`hunk`. Rust and Native also support indexed Amiga static link libraries
through `format=hunklib`.

`prepare=segment(key=value, ...)` selects a `.segment` in the declaring
module or from one of its imports. Named arguments bind to the segment's
formal parameters. Use braces around a nonempty comma-separated operand list
to pass it as a single macro argument. The segment receives `output_section`, a generated section identifier.
It can also accept `name`, the quoted output basename. Declare the generated
section with `.section .{output_section}, kind=code` or a different section kind for
your format. The output includes that section first, followed by the sections
listed in `sections=`. List any additional sections the segment declares by
name. The body uses ordinary source directives, symbol references and
relocations.

Save the following as `arith.asm`:

```asm
.module arith
.cpu 68000
.section code, kind=code
.pub
answer:
    moveq #42,d0
    rts
.priv
.endsection
.output "lib/arith.lib", format=hunklib, sections=code
.endmodule
```

Create its output directory and assemble the module as the root:

```sh
mkdir -p lib
opforge arith.asm
```

The result is the indexed archive `lib/arith.lib`, with the public export
`arith.answer`. A module loaded only by `.use` contributes source without writing
its own library artifact. The Rust CLI can select several roots by repeating
`-i` when you need several independent outputs.

By default, the listed sections form one archive member. Add
`members=sections` to make each selected section a separate member:

```asm
.output "build/arith.lib", format=hunklib, sections=entry,helper,constants,unused, members=sections
```

Mark address labels with `.pub` to export qualified names such as
`arith.answer`. Put routines that should be selectable independently in
separate sections. With `members=sections`, references within a section
remain local relocations, and 32-bit absolute references to other sections
pull in those members at link time. Helpers, data, and BSS can remain private
in source. Keep code that relies on fall-through or on fixed relative offsets
in the same section.

References must resolve during assembly and relocation targets must belong
to the selected sections. The Hunk index uses 16-bit longword counts and
member offsets, and 16-bit byte offsets for label definitions. Section
alignment can be up to four bytes.

Rust and Native can also assemble and link the application in one command.
Declare an archive at module scope. Its exports are available through a namespace.

#### Consume a static Hunk archive

With `lib/arith.lib` built as above, save this as `main.asm` beside `arith.asm`:

```asm
.module main
.cpu 68020
.linklib "lib/arith.lib" as arith
.section entry, kind=code
    jsr arith.answer
    rts
.endsection
.output "app.hunk", format=hunk, sections=entry
.endmodule
```

```sh
opforge main.asm
```

The emitted `app.hunk` contains the caller and the archive member exporting
`arith.answer`.

Omit `as arith` to use the filename stem as the namespace. Use an explicit
alias when the stem is not a valid identifier or when another namespace is
clearer. An export that already begins with the filename stem and a dot has
that prefix replaced by the chosen namespace. For example, the export
`arith.answer` becomes `math.answer` with `as math`. A flat export named
`Get` is available as `arith.Get`. The linker uses the exact case-sensitive
name recorded in the archive.

Use an explicit binding such as `.linklib "lib/arith.lib", answer=arith.answer`
to expose just that export as `answer` in source. Quote the export name
if it contains characters outside opForge identifier syntax. Imported addresses
can be used in supported 32-bit absolute relocation fields.

A module brought in through `.use` can declare its own `.linklib`.
Each path is resolved relative to the declaring file or through an include
root such as `-I`. The linker selects members from the declared archives,
searching for exports in declaration order. The Rust CLI's `--dependencies` option
includes the archive files in the build rule.

Native accepts relative archive paths, including paths found through `-I`.
Its limits are 127 declared symbol bindings, 16 emitted hunks, 1 MiB per
input archive, and 1 MiB of initialized bytes across the linked sections.
Every usable export in a declared namespace counts toward the binding limit.
The executable includes only the archive members needed by the program and
their dependencies.

To link a prebuilt caller object that imports `arith.answer`, use the Rust
`link` subcommand:

```sh
opforge link caller.o --library build/arith.lib -o build/app.hunk
```

Pass additional objects as positional arguments and repeat `--library` for
additional archives. The executable starts at the first code section of the
first object, which must begin with entry code. The linker pulls members when
their exports satisfy unresolved references, including references from other
selected members. Matching is case-sensitive, and libraries are searched in
command-line order.

A selected member contributes its entire contents. For the split archive
above, a call to `arith.answer` can pull in `entry` and the sections it
references while omitting `unused`. The same rule applies across archives.
For example, this link can omit the entire `graphics.lib` archive when
neither the caller nor a selected member refers to it:

```sh
opforge link caller.o --library arith.lib --library graphics.lib -o app.hunk
```

The linker accepts `HUNK_UNIT` objects, indexed `HUNK_LIB` archives, and
archives formed from concatenated `HUNK_UNIT` records. It supports `HUNK_RELOC32`,
section-relative exports, 32-bit absolute external references, and named
symbols. Other relocation forms, absolute definitions, and object line-debug
records require a linker that supports them. For example, a vasm caller assembled
with `-Fhunk` can also link with `vlink -bamigahunk -Bstatic`.

An opForge build can also use a library module’s source through `.use` to produce
an integrated executable. Standalone `format=hunk-object` and
`format=c64os-library` output remain reserved.

#### Generate an AmigaOS Resident library

A classic AmigaOS `.library` is a relocatable Hunk load file with an Exec Resident
tag in its first code hunk. Use the
[`amigaos.library.output` module](../support/amigaos/library_output.asm) to generate
that hunk, library base initialization and the standard Open, Close, Expunge and
Reserved vectors.

```asm
.module arith
.cpu 68000
.use amigaos.library.output as libout

.section routines, kind=code
answer .block
    moveq #42, d0
    rts
.bend
.endsection

.output "arith.library", format=hunk, sections=routines, prepare=libout.resident(version=1, revision=2, vectors={answer})
.endmodule
```

Save this independent example as `arith-resident.asm` in the repository root,
then run:

```sh
opforge arith-resident.asm -M support/amigaos -I support/amigaos
```

This writes `arith.library` with its Resident in the first Hunk. The macro uses
the output basename as the Resident name.
`version` accepts 0–255 and `revision` accepts 0–65535. List the exported
routine labels in ABI order and include the sections they reference.
Subsequent versions can append functions while retaining existing offsets.

For a custom Resident, include [`exec_library.i`](../support/amigaos/exec_library.i)
and put `.exec_library "arith.library", 1, 2, "arith.library 1.2"` at the start
of the first emitted section. Follow it with `.long` entries for the exported
routine labels and `.exec_library_end` to terminate the table.

Install the file in `LIBS:` or pass its full path to Exec's `OpenLibrary`.
Pass the required major version in `D0`. On success, put the returned library
base in `A6` and call the first function with `jsr -30(a6)`. Additional
functions are at `-36(a6)`, `-42(a6)`, and so on. Each function defines its
argument and result registers. When finished, pass the base to
`CloseLibrary`. The supplied lifecycle code shares one base across opens
and defers an expunge until the last caller closes it. For callers,
the [AmigaOS source modules](../native/motorola68000/amigaos/platform/libraries/README.md)
provide named vectors and inline function helpers such as `.exec.openLibrary`,
`.dos.write`, and `.clock.readEClock` when timer is imported as `clock`.
Omit arguments that are already in their ABI registers. Pass `base=a6`
when `A6` already holds the selected library or device base.

Select a library module as a build root to emit its `.library`. The Rust CLI
can assemble the library and its caller in one invocation by selecting both
roots with `-i`. The caller opens the separate file at runtime.

#### Include Hunk debug records

The Rust and Native assemblers can attach debugger information to a Hunk executable.

Save this as `tool.asm`:

```asm
.module tool
.cpu 68000
.section code, kind=code
.pub
start:
    moveq #0,d0
    rts
.priv
.endsection
.output "build/tool.hunk", format=hunk, sections=code, debug=full
.endmodule
```

```sh
mkdir -p build
opforge tool.asm
```

The executable `build/tool.hunk` includes the debugging records selected below.

- `debug=line` records source file paths and physical line numbers for emitted
  statements in code sections, including statements from included files.
- `debug=full` adds section-relative labels in code, data and BSS. Use the
  qualified symbol name for a debugger breakpoint, for example `main.worker`.
- Omit `debug` for a plain executable. The option belongs to the source
  `.output` directive.

PUAE uses the paths recorded by the assembler. For Native builds these can be
AmigaDOS paths such as `Work:worker.inc`. Breakpoints can use the recorded
location, for example `Work:worker.inc:4`.

Native debug builds replay module source to retain line locations. Ordinary
builds can reuse compiled modules through the OFM cache.

#### 3.10.1 Root input

- `-i` accepts a **file** or **folder**.
- Folder input must contain exactly one `main.*` file (case-insensitive, `.asm` or `.inc`).
- The folder name becomes the **input base** (used for default output names).

#### 3.10.2 Module identity

- If a file has no explicit `.module`, it defines an **implicit module** whose id
  is the filename stem (without the final extension). An ASCII digit-leading
  stem gets an underscore prefix: `6502_driver.asm` defines `_6502_driver`,
  importable with `.use _6502_driver`. Other stems are unchanged and must be
  valid module identifiers; use an explicit `.module` for a different identity.
  Distinct dependency files with the same derived id are ambiguous, including
  `6502_driver.asm` and `_6502_driver.asm`.
- If explicit modules exist, all top-level content must be inside `.module` blocks.
- The **root module** is:
    - the module matching the entry's derived module id (case-insensitive), or
    - the first explicit module if no match exists.

#### 3.10.3 Module resolution

- Search roots: the **entry file directory**, followed by each `-M/--module-path`
  directory in CLI order. Duplicate roots are scanned once.
- Each search root is scanned recursively for module source files.
- Extensions: fixed to `.asm` and `.inc`.
- Module id matching is **case-insensitive**.
- Explicit `.module` declarations define module identity; the filename stem is
  used only when a file contains no explicit module declaration.
- If a file defines multiple modules, only the requested module is extracted.
- Missing or ambiguous module ids are **errors**; errors include an import stack.
- The entry file determines the first search directory. Every module declared in
  that file participates in the dependency graph; it is not exempt from ordering.
  Configuration traverses imports in source order, places each configured
  dependency before its importer, and includes each module once. It evaluates
  direct compile-time assignments and conditions before executing macro calls.
  A macro write that activates a later conditional `.use` does not change this
  publication order; the actual import still controls symbol visibility and
  suppression of unreferenced imported blocks. Runtime expansion cannot discover
  new modules, and `.use` must remain at module scope. Cycles among configured
  imports are errors, including cycles through an entry-file module. Modules in
  other files are loaded only when selected during configuration.

#### 3.10.4 Visibility rules

- `.pub`/`.priv` control **runtime symbol** visibility (labels/constants/vars).
- Macro/segment exports are **not** filtered by `.use`.

#### 3.10.5 Root metadata output rules

Output base precedence:

1. `-o/--outfile`
2. `.meta.output.<target>.name`
3. `.meta.output.name`
4. input base (file basename or folder name)

Examples in the repo:
- [examples/module_use_autoload.asm](../examples/opcore/module_use_autoload.asm)
- [examples/module_metadata_output.asm](../examples/opcore/module_metadata_output.asm)
- [examples/project_root/main.asm](../examples/opcore/project_root/main.asm)

### 3.11 Target CPU

The `.cpu` directive selects the active instruction set, operand rules, and any
family-specific assembler behavior. The accepted identifiers are easiest to
read when grouped by CPU family. CPU identifiers are case-insensitive, and the
same canonical names and registered aliases are accepted by both `.cpu` and the
CLI `--cpu <ID>` option.

On native AmigaOS, a selected `.cpu` can load another target from the same BS53
catalog build. The switch applies to following statements and persists when an
include or macro returns. A flat `.if`, `.match` or `.while` can select a different
CPU when preparation can evaluate its guard, including guards that read the live
PC. A `.for` with a known count can switch targets during its iterations. Skipped
arms and zero-iteration loops leave the active CPU unchanged.

Native can also change targets in a flat `.match` with a forward selector
that sizing can resolve. Preparation retains the branch when its arms have
no file actions. Source syntax still binds under the preparation CPU. The
selected `.cpu` takes effect during sizing and emission, including for the
byte order of later data.
Rebuild the executable and regenerate external packages together when
upgrading an older native installation.

#### 3.11.1 Intel 8080 family

```
.cpu 8080    ; alias for 8085
.cpu 8085
.cpu z80
```

Use these selectors for Intel 8080/8085 syntax and the Z80 dialect surface.

#### 3.11.2 MOS 6502 family

```
.cpu 6502
.cpu m6502
.cpu 65c02
.cpu 65816
.cpu 65c816
.cpu w65c816
.cpu 45gs02
.cpu m45gs02
.cpu mega65
.cpu 4510
.cpu csg4510
```

This family spans baseline 6502 syntax through 65C02, 65816, and Mega65/4510
extensions.

##### 3.11.2.1 65816 runtime-state directives

65816 support includes the phase-1 instruction set and phase-2 24-bit addressing work:
- Implements selected 65816 mnemonics and operand forms.
- Includes long memory forms for `ORA`, `AND`, `EOR`, `ADC`, `STA`, `LDA`, `CMP`, and
  `SBC` (`$llhhhh` and `$llhhhh,X`).
- Includes stack-relative forms (`d,S` and `(d,S),Y`) for `ORA`, `AND`, `EOR`, `ADC`,
  `STA`, `LDA`, `CMP`, and `SBC`.
- Includes wide-address output/layout workflows (`.org`, `.region`, `.place`, `.output
  image=...`, HEX/BIN emission).
- Includes `REP`/`SEP`-driven M/X width-state tracking for supported width-sensitive immediate mnemonics.

**`.assume` directive:**

```
.assume e=0, m=8, x=8, dbr=$7e, pbr=$80, dp=$1000
.assume dbr=auto
.assume pbr=auto
```

`.assume` sets explicit 65816 runtime-state assumptions. The assembler uses
these assumptions to resolve ambiguous addressing modes (for example
absolute-vs-long and direct-page offset selection).

- Includes explicit per-operand mode overrides for ambiguous bank/page forms:
  `,d`, `,b`, `,k`, and `,l`.
- Uses current assembly address bank as the default `PBR` assumption for `JMP`/`JSR`
  absolute-bank resolution when `.assume pbr=...` is not set.

**Mode-selection precedence:**

For ambiguous bank/page-sensitive operands, opForge resolves in this order:

1. explicit operand override (`,d`, `,b`, `,k`, `,l`)
2. global `.assume` state (`dbr`, `pbr`, `dp`, plus `e/m/x` for widths)
3. automatic deterministic fallback

**Conservative state invalidation:**

- `PLB` invalidates known `DBR`.
- `PLD` and `TCD` invalidate known `DP`.
- `.assume dbr=auto` / `.assume pbr=auto` clear explicit bank overrides and return
  to inferred bank behavior.

Migration note:
- Source that previously relied on stack-sequence inference (`PHK/PLB`,
  `LDA #imm ... PHA ... PLB`, `PEA ... PLB`, and related `... PLD` patterns)
  should be updated to use explicit operand overrides and/or local `.assume`
  updates at the relevant call sites.

Current 65816 limits:
- PRG load-address prefix remains 16-bit.
- Full automatic banked-state inference is not implemented (`.assume` plus explicit
  overrides provide control).
- Uses checked address arithmetic and explicit diagnostics for overflow/underflow paths
  in placement, linking, and image emission.

#### 3.11.3 Motorola 6800 family

```
.cpu 6809
.cpu m6809
.cpu mc6809
.cpu 6309
.cpu m6309
.cpu h6309
.cpu hitachi6309
.cpu hd6309
```

These selectors cover the Motorola 6809 lineage and the HD6309-compatible
variants.

#### 3.11.4 Motorola 68000 family

```
.cpu 68000
.cpu m68000
.cpu mc68000
.cpu 68010
.cpu m68010
.cpu mc68010
.cpu 68020
.cpu m68020
.cpu mc68020
.cpu 68030
.cpu m68030
.cpu mc68030
.cpu 68040
.cpu m68040
.cpu mc68040
.cpu 68080
.cpu m68080
.cpu mc68080
```

Motorola 68000-family support spans the shipped CPU lineage from `68000`
through `68080`.

`68010` keeps baseline `68000` addressing. `68020`, `68030`, and `68040`
accept the shipped `68020+` full-extension addressing forms. `68040`
additionally accepts `MOVE16` and rejects `CALLM`, `RTM`, and `MOVEC CAAR`.

The shipped `68080` surface includes the full currently documented integer,
AMMX, and legacy FPU assembler-visible families, including E/B register
namespaces and `.fpu 68080`.

##### 3.11.4.1 FPU and coprocessor selection

```
.fpu none
.fpu 68881
.fpu 68882
.fpu 68040
.fpu 68080

.apollo on
.apollo off
```

On Motorola 68000-family CPUs, `.fpu none` disables optional FPU acceptance,
`.fpu 68881` and `.fpu 68882` are legal on `68020` and `68030`, and
`.fpu 68040` is legal on `68040`, while `.fpu 68080` is legal on `68080`.

On `68080`, `.cpu 68080` defaults to the Apollo-enabled full profile; `.apollo on`
is accepted as an explicit no-op, and `.apollo off` is rejected
deterministically because strict compatibility mode is not implemented in this
full-profile build.

Current MMU scope remains intentionally narrow: `PFLUSH` is accepted on
`68030` and `68040`, and the shipped `68040` MMU-related `MOVEC` register
surface remains available. Broader PMMU/MMU instruction families stay out of
scope.

Current FPU scope is selector-driven and assembler-only. `.fpu 68881` and
`.fpu 68882` enable the external coprocessor surface on `68020` and `68030`,
while `.fpu 68040` enables the integrated `68040` core FPU subset on `68040`,
and `.fpu 68080` is the integrated target on `68080`. The `68040` integrated
path intentionally excludes external-coprocessor-only `FSIN`-class
transcendental and extended-math mnemonics. Assembler acceptance follows the
documented programmer-visible instruction surface, but opForge does not model
runtime assist behavior or CPU/FPU execution semantics for those operations.

For package-selected call operands, Rust and the native assembler require every
argument to have valid syntax, but only consumed arguments need resolved values.
For example, with `.cpu 68020` and `.fpu 68881`,
`FSINCOS FP0,.pair(FP6,FP7,missing)` uses the first two pair arguments and does not
require a definition of `missing`. Selected arguments still require the correct
register class; empty arguments, a trailing comma or incomplete expressions reject.
An ordinary use of `missing` elsewhere still requires its definition.

Reference fixtures under `examples/motorola68000/` include broad FPU surface
examples such as `68020_fpu_allmodes`, `68020_fpu_instruction_catalog`,
`68020_fpu_registers`, `68030_pflush_external_fpu`, and
`68040_integrated_fpu`, alongside 68080-focused fixtures such as
`68080_integer_addressing_matrix`, `68080_ammx_addressing_matrix`,
`68080_fpu_surface`, and `68080_full_additional_surface`, with matching
checked-in outputs under `examples/reference/motorola68000/`.

### 3.12 End of assembly

```
.end
```

### 3.13 Preprocessor directives

Preprocessor directives are dot-prefixed:

```
.ifdef NAME
.ifndef NAME
.elseif NAME
.else
.endif
.include "file"
```

Notes:
- `#` is used for immediate operands; preprocessor directives must use dot form.
- Preprocessor directives run before macro expansion.
- Assembly `.if`/`.match` and repetition activity is owned by assembly traversal,
  not the preprocessor. Rust retains deferred includes for that traversal rather
  than opening them while preprocessing a dormant definition or branch.
- Repeat `-D/--define NAME[=VALUE]` to define preprocessor names. Names are
  case-insensitive, an omitted value is `1`, and the last definition wins.
  A zero or empty value still counts as defined in `.ifdef` and `.elseif`.
  Ordinary source expands whole names as text. Quoted text and comments keep
  their spelling. Includes and imported modules inherit the definitions.
- The native AmigaOS CLI supports up to 4 KiB of definition arguments,
  including one terminator per argument, and 16 nested conditional frames.
  Native replacements expand within a single source line.
- The native AmigaOS CLI renders root `.output` and `.mapfile` requests from
  completed layout. Omit the map's `symbols` option or use `symbols=none` for
  region and section rows, including unplaced sections. Use `symbols=all`
  for every collected declaration or `symbols=public` for public declarations.
  Map rows preserve declaration spelling and reflect final values. Artifact
  paths follow AmigaDOS volume and directory syntax, such as
  `Work:build/layout.map`.
- Root `.exportsections dir="build/sections", format=bin` writes an individual
  `<section>.bin` file for each initialized section, including unplaced sections
  and sections omitted from a Hunk output. Add `include=bss` to write empty files
  for BSS sections. File names use the declared section spelling and follow the
  destination filesystem's naming rules.
- Root `.meta` block and inline forms are consumed before native instruction
  selection. Supported `.hex` and `.bin` output settings use the final native
  image. Use `-l` or `--list [file]` to write a listing for a successful flat
  assembly, placed BIN output, or Hunk output. Rows inside a section include
  its declared name. A Hunk listing includes the rows for sections omitted from
  the Hunk file. Its generated-output summary includes placed initialized
  bytes. Source can request the same output with `.meta.output.list` or
  `.list` within a metadata output block. An omitted name uses the output
  base and `.lst`. A CLI listing name takes precedence over source metadata.
  Macro definitions are omitted. A macro call lists the generated `.block`
  and `.endblock` at the call's line number. Its substituted body, including
  comments and blanks, keeps the definition's line numbers.
  A `.segment` or `.statement` call lists the substituted body in the caller's
  scope. A call label appears on the first body row, or on its own row at the
  call site when the body is empty.
  When a macro, segment, or statement acquires a source file with `.include`,
  the child rows display their file's line numbers. The footer counts the
  expanded template's include directive once.
  For an include deferred by an assembler conditional, the footer counts
  the authored directive. Inactive include directives are omitted from
  display.
  Loop bodies list the rows for each executed visit with their original
  source line numbers. This includes `.bfor` and `.bwhile` iteration-local
  declarations. The listing omits loops in inactive branches and retains
  ordinary inactive lines. Physical counted and iterable `.for` and
  `.bfor` bodies, and physical `.while` and `.bwhile` bodies, can list
  rows acquired through direct `.include` directives. Direct source
  includes inside a loop in an initially expanded template also display
  their acquired rows. After a deferred include ends static template
  expansion, the footer counts later authored calls once, including calls
  inside a loop. Their expanded rows still display. Calls in materialized
  loops before that cutoff and listing diagnostics remain pending.

## 4. Pseudo instructions

### 4.1 Macros

```
NAME .macro a, b=2
    .byte .a, .b
.endmacro
```

`.endm` is an alias for `.endmacro`.

Alternate directive-first form:

```
.macro NAME(a, b=2)
    .byte .a, .b
.endmacro
```

Invoke with `.NAME`:

Parenthesized call form:

```
.NAME(1)
```

Qualified calls can also appear inside another macro's body. After
`.use library as lib`, a body can call `.lib.EMIT 13` without a separate selected
import to preload `EMIT`. Ordinary import visibility still applies; inactive
branches and unused macro bodies do not force template loading.

### 4.2 Macro parameters

- Positional: `.1` .. `.9`
- Named: `.name` or `.{name}`
- Full argument list: `.@`
- Text form: `@1` .. `@9`

Calls to `.macro` and `.segment` definitions accept positional arguments,
named arguments written `name=value`, or positional arguments followed by
named arguments. Match names case-insensitively. Named arguments may appear in
any order, and unfilled parameters use their declared defaults. Each parameter
can be supplied once, and every parameter without a default needs a value.

```
EMIT .macro value, count=1, marker=0
    .byte .value, .count, .marker
.endmacro

.EMIT 42, marker=7
.EMIT(marker=7, value=42)
```

Both calls emit `42, 1, 7`. With named arguments, `.@` expands to values in
parameter declaration order, including defaults. Use `==` for equality in an
argument expression.

A parameter named `block` is valid in an instruction operand such as
` lea .block,a0`. In an inactive macro branch, operands named `macro`,
`endmacro`, `segment` or `endsegment` do not open or close native acquisition
scopes. This does not establish support for active template-marker operands;
the Rust preprocessor currently rejects active ` lea .macro,a0` as a nested
definition.

For a positional-only call, `.@` preserves the arguments supplied by the
caller; omitted trailing defaults are not added to that list. A direct
parameter reference such as `.b` still sees its default. This call emits only
`42`:

```asm
PAIR .macro a, b=7
    .byte .@
.endmacro
.PAIR 42
```

Text parameters can compose a nested call's name. For example, this emits `42`:

```
EMIT1 .macro value
.byte .value
.endmacro
OUTER .macro suffix,value
.EMIT@1 .value
.endmacro
.OUTER 1,42
```

The expanded name uses ordinary macro scope lookup and import visibility.

### 4.3 Segment macros

`.segment` defines a macro that expands inline without an implicit
`.block/.endblock` wrapper:

```
INLINE .segment v
    .byte .v
.endsegment

.INLINE 7
```

Alternate directive-first form:

```
.segment INLINE(v)
    .byte .v
.endsegment
```

`.ends` is an alias for `.endsegment`.

Named segment arguments also bind by declaration order, not by call order:

```asm
PAIR .segment first, second=7
    .byte .@
.endsegment
.PAIR 42
.PAIR second=8, first=43
```

The two calls emit `42, 43, 8` (decimal). The positional-only call passes one
value to `.@`; the named call normalizes its arguments into declaration order.

### 4.4 Statement patterns (`.statement`)

`.statement` defines a patterned statement signature that is matched when the
statement label appears without a leading dot:

```
.statement move.b char:dst "," char:src
    .byte 'b'
    .byte '.dst', 0
    .byte '.src', 0
.endstatement

move.b d0, d2
```

Rules:
- Typed captures use the explicit `type:name` form (e.g. `byte:val`, `char:reg`).
- Literal commas must be quoted as `","` inside signatures.
- Statement labels may include dots (e.g. `move.b`, `move.l`).
- Boundary spans `[{ ... }]` enforce adjacency rules within the span.

Capture types (built-in):
- `byte`, `word`, `long`, `char`, `str`
- `byte` matches a single token that is either a numeric literal in `-128..=255`, an
  identifier/register, or a 1-byte quoted string.
- `word` matches a single token that is either a numeric literal in `-32768..=65535`, an
  identifier/register, or a 1-2 byte quoted string.
- `long` matches a single token that is either a numeric literal in
  `-2147483648..=4294967295` or an identifier/register. Quoted strings do not match
  `long`.
- Capture matching is single-token only. Multi-token expressions such as `label+4` or
  `1<<24` do not match `long` captures.

Reference example: [examples/statement_expansion.asm](../examples/opcore/statement_expansion.asm)

Expansion model:
- `.statement` definitions are expanded by the macro processor **before parsing**.
- Each module has a flat statement keyword registry. Blocks and namespaces do
  not create nearer statement overload scopes. `.use` controls exposed keys,
  including selected names, aliases and full module qualification.

### 4.5 Scope and namespace interaction (`.macro`, `.segment`, `.statement`)

This section describes how compile-time definition lookup and expansion-time
symbol scopes interact.

Definition-time behavior:
- `.macro` and `.segment` definitions are namespace-aware:
  - names are qualified by the active `.namespace` stack
  - lookup prefers the nearest namespace, then outer namespaces, then global
- `.block` does **not** add macro/segment name qualification.
- `.statement` keyword lookup is flat within the module, independent of block
  and namespace nesting. Imported keys follow `.use` exposure rules. Statements
  and dot-invoked macros/segments have independent name registries.

Expansion-time behavior:
- `.macro` expands with an implicit `.block` / `.endblock` wrapper.
  - Symbols created inside the expanded body are scoped to that generated block.
  - If the invocation has a label, that label is attached to the generated `.block` opener.
- `.segment` expands inline with **no** implicit scope wrapper.
  - Labels/symbol assignments in the body resolve in the caller's current scope.
- `.statement` expansions are also inline (no implicit `.block`).
  - Use an explicit `.block` inside the statement body when local symbol isolation is required.

Definition constraints:
- Nested `.macro`/`.segment` definitions are not supported.
- Nested `.statement` definitions are not supported.
- `.statement` cannot be defined inside `.macro` or `.segment` bodies.

Example:

```
.namespace outer

ADD1 .macro x
tmp .const 1        ; local to generated implicit .block
    .byte .x + tmp
.endmacro

INLINE .segment x
tmp .const 2        ; resolves in caller scope (no implicit block)
    .byte .x + tmp
.endsegment

.statement emit1 byte:v
tmp .const 3        ; resolves in caller scope unless body adds explicit .block
    .byte .v + tmp
.endstatement

.endn
```

## 5. Command line options

The source language is shared, but the two executables are not interchangeable.
Use the option reference for the implementation you are running. Both use the
source `.cpu` to override a CLI-provided initial target when reached.

### Shared flag names

| Flag | Purpose | Important differences |
|---|---|---|
| `-i, --infile FILE\|DIR` | Select a source file or project directory. | Rust accepts repeated explicit roots; Native accepts one root and selects `main.asm` from a directory. |
| `-I, --include-path DIR`, `-M, --module-path DIR` | Add include/module search roots, repeatable. | The root source directory is part of the default search. |
| `-D, --define NAME[=VALUE]` | Define a preprocessor name, repeatable. | Use the platform shell's quoting rules. |
| `--cpu ID` | Set the initial CPU. | Without it, use the root `.cpu` or the implementation's default. |
| `-P, --package-path DIR` | Set a package root. | Each implementation expects its own package format. |
| `-l, --list [FILE]`, `-b, --bin [FILE]`, `-x, --hex [FILE]`, `-s, --srec [FILE]`, `--hunk [FILE]` | Request listings or assembled artifacts. | Rust additionally accepts explicit binary ranges, described below. |
| `-g, --go ADDRESS` | Set a HEX or S-record start address (4–8 hex digits). | Hunk output does not use this flag. |
| `--Werror` | Fail if warnings occur. | Diagnostic rendering differs by implementation. |
| `-q, --quiet` | Reduce output. | Rust suppresses diagnostics on successful assembly; Native suppresses progress and build summaries, not errors or cache-unavailable warnings. |
| `-h, --help`, `-V, --version` | Print help or build identity. | Native also identifies the package contract. |

### Rust CLI

```text
opforge [OPTIONS] [INPUT]...
```

Omitted input selects `.`. A folder must contain one eligible `main.*` root;
use repeated `-i` for several roots. For example, from a project's root:

```sh
opforge -i src/main.asm -I src/include -M src --hunk tool.hunk
```

This requests the explicitly named Hunk artifact `tool.hunk` in the working
directory.

Rust-only options:

| Options | Purpose |
|---|---|
| `-o, --outfile BASE` | Output basename (or directory when using multiple inputs). Does not request an artifact by itself. |
| `-b [FILE:ssss:eeee\|ssss:eeee\|FILE]`, `-f, --fill HH` | Emit binary images, optionally with ranges (repeatable); the default fill is `FF`. |
| `--dependencies FILE`, `--dependencies-append`, `--make-phony` | Write, append, and optionally add phony targets to Makefile dependency rules. |
| `--labels FILE`, `--vice-labels`, `--ctags-labels` | Write symbol labels, optionally in VICE or ctags format. |
| `--format text\|json`, `--diagnostics-style rustc\|classic` | Select machine-readable or text diagnostics and the text style. Defaults: `text`, `rustc`. |
| `--fixits-dry-run`, `--apply-fixits`, `--fixits-output FILE` | Plan machine-applicable fixes without edits, apply them after diagnostics, or write a structured JSON plan. Dry-run and apply are mutually exclusive. |
| `-E, --error FILE`, `--error-append`, `--no-error` | Route diagnostics to a file, append, or disable diagnostic routing. |
| `-w, --no-warn`, `--Wall` | Suppress warnings or enable all warning classes. |
| `-c, --cond-debug`, `--line-numbers`, `--tab-size N`, `--verbose-list` | Configure listing details. |
| `--fmt`, `--fmt-check`, `--fmt-write`, `--fmt-stdout`, `--fmt-config FILE` | Format source or control formatting. See [Formatter configuration](#51-formatter-configuration). |
| `--opasm-package FILE` | Prefer an explicit runtime `.opasm` over artifact or bundled packages. |
| `--print-capabilities`, `--print-cpusupport` | Print deterministic metadata and exit. |
| `--pp-macro-depth N`, `--max-loop-iterations N` | Bound preprocessor macro expansion and assembly loops (defaults: 64 and 65536). |
| `--input-asm-ext EXT`, `--input-inc-ext EXT` | Add a direct-source or folder-root extension. |

Rust CLI output and formatting rules:
- If multiple inputs are provided, `-o` must be a directory and explicit output
  filenames are not allowed; each input uses its own base name under the output
  directory.
- An output type is optional with multiple inputs, so validation-only runs are
  supported. The Rust CLI writes artifacts only when an output is explicitly
  requested; `-o` provides a base name for requested outputs with omitted
  filenames, but does not request output by itself. The shared library's default
  output policy is unchanged.
- An explicitly named `--hunk FILE` path resolves from the working directory.
  The default output names derive from the selected input or `-o`; use an
  explicit path when the output location matters. A literal source `.output`
  path is relative to the working directory or configured output directory.
- Formatter mode (`--fmt`, `--fmt-check`, `--fmt-write`, `--fmt-stdout`) requires at
  least one input and cannot be combined with assembler output flags or fixit options.
- `--fmt-stdout` requires exactly one input.
- `-b` without a range emits a binary that spans the emitted output.
- For Intel HEX, `-g` writes a Start Segment Address record for 16-bit values and a
  Start Linear Address record for wider values.
- For S-record output, `-g` writes the start address into the S7/S8/S9 termination
  record; without `-g`, the termination address is zero.
- `--hunk` does not currently consume `-g`; AmigaOS executable hunks remain
  loader-relocatable and use the Hunk segment/relocation records emitted by
  the Hunk writer.
### Native AmigaOS CLI

```text
opforge [OPTIONS] FILE|DIRECTORY
```

Omitted input selects `.`. A directory selects its `main.asm`; there is one
root. For example, from the project directory with a deployed package tree:

```text
opforge src --package-path PROGDIR:cpu-support --hunk tool.hunk
```

This assembles `src/main.asm` and requests a Hunk artifact named `tool.hunk`.
With no command-line or source output request, Native only validates.

| Native-only options | Purpose |
|---|---|
| `--runtime-package FILE` | Load an explicit BS53 runtime capsule. This is not a Rust `.opasm`. |
| `-d, --dialect NAME` | Select a package dialect. |
| `--incremental-dir DIR` | Set the module object and metadata directory (default: `build/ofm`). |
| `--rebuild` | Rebuild modules even when cached objects are fresh. |
| `--reference-modules` | Use shared reference module preparation. |
| `--capture-dir DIR` | Set the disk scratch directory (default: `build/scratch`). |

Native uses incremental reuse by default. Relative cache and scratch paths
are based on the working directory. Reuse depends on timestamps, file sizes,
dependency rebuilds, and compatibility checks, not source hashes. Use one
writer per cache directory. `--quiet` hides progress and build summaries,
but errors and cache-unavailable warnings remain visible.

**Package upgrade.** Install the Native executable and matching BS53
`cpu-support/` tree together. Do not mix an old executable with a new package
tree, or a new executable with old CPU-support assets. The
[Native build and deployment guide](../native/README.md#native-opforge) shows how
to build a fresh pair; copy the generated `opforge` and `cpu-support/` together.
The normal Native lookup uses `PROGDIR:cpu-support`; `-P DIR` selects another
matching tree. Verify the executable with `opforge --version`.

### 5.1 Formatter configuration

The formatter operates in four modes: `--fmt` (in-place, shorthand for
`--fmt-write`), `--fmt-write` (in-place), `--fmt-check` (dry-run), and
`--fmt-stdout` (single file to stdout). Formatter mode cannot be combined with
assembler output flags.

The current formatter surface is intentionally small and conservative. The goal
is predictable cleanup of layout and casing, not large-scale source rewriting.

Project-mode formatter resolution:
- `--fmt`, `--fmt-check`, and `--fmt-write` expand directory inputs exactly as before.
- The same three modes now also expand root source-file inputs through the linked module
  graph, so formatting one root module can cover its companion module files.
- `--fmt-stdout` remains single-file only and does not expand linked modules.

Formatter config (`--fmt-config`) currently supports these keys:

```toml
[formatter]
profile = "safe-preserve"            # only supported profile in Phase 1
preserve_line_endings = true
preserve_final_newline = true
indent_char = "space"                # space|spaces|tab|tabs
label_alignment_column = 8           # alias: code_column
max_consecutive_blank_lines = 1      # alias: max_blank_lines
align_unlabeled_instructions = true  # align unlabeled opcodes to code column (data directives also align)
split_long_label_instructions = true  # if label exceeds column, move mnemonic to next line
label_colon_style = "keep"           # keep|with|without
directive_case = "keep"              # keep|upper|lower
label_case = "keep"                  # keep|upper|lower|lower_camel|upper_camel|upper_snake
routine_label_case = "keep"          # role-aware override for routine-entry labels
data_label_case = "keep"             # role-aware override for data labels
constant_label_case = "keep"         # role-aware override for assignment/.const/.set labels
mnemonic_case = "keep"               # keep|upper|lower (alias: opcode_case)
register_case = "keep"               # keep|upper|lower
hex_literal_case = "keep"            # keep|upper|lower
```

Validation is strict:
- unknown keys are errors
- duplicate keys are errors (including alias duplicates)
- invalid value types are errors
- unsupported `profile` values are errors
- without `--fmt-config`, formatter runs always use built-in defaults and do not
  auto-discover `.opforgefmt.toml`

Label-casing behavior:
- `label_case` applies as the generic fallback for label definitions.
- `routine_label_case`, `data_label_case`, and `constant_label_case` override
  `label_case` for symbol-aware formatter runs when a label can be classified by role.
- Formatter rewrites now update matching same-file label usages, and project-mode
  formatter runs also rewrite selective `.use module (item)` imports plus imported
  symbol references when the defining module changes case.

Example repository formatter config for native Motorola 68000 work:

```toml
[formatter]
profile = "safe-preserve"
indent_char = "tab"
label_alignment_column = 1
align_unlabeled_instructions = true
split_long_label_instructions = false
label_colon_style = "without"
label_case = "keep"
routine_label_case = "lower_camel"
data_label_case = "upper_camel"
constant_label_case = "upper_snake"
mnemonic_case = "lower"
register_case = "lower"
```

One practical invocation for the Motorola 68000 AmigaOS tree is:

```text
opforge -i native/motorola68000/amigaos/tests/tkvm/tokvm_interpreter.asm \
  --fmt-check \
  --fmt-config .opforgefmt.toml
```

The repository workflow wrapper for supported native Motorola 68000 roots is:

```text
scripts/workflow/run_native_68000_format_gate.sh
```

## 6. Messages

**Rust.** The default text style points to the source with a span and can add
notes, help, or suggestions. For example, validate `bad.asm` with
`opforge --diagnostics-style rustc bad.asm`; use `--format json` when tooling
needs structured diagnostics and `--diagnostics-style classic` for traditional
text rendering.

**Native AmigaOS.** Use `opforge bad.asm --quiet` to suppress the progress and
build summary during troubleshooting. Errors still report the source path and
line in AmigaOS text format. Native does not accept Rust's JSON, diagnostic
style, or fixit flags. For example, a reached missing include is still
diagnosed when progress is quiet.


Diagnostics include a line/column and a highlighted span in listings. Terminal
output may use ANSI colors to highlight the offending region.

Listings use physical source line numbers, including source reached through
includes and macros. Implicit module wrappers are internal scope scaffolding
and have no listing rows or contribution to the listing's line total. Symbol
tables retain their qualified module names.

Listing rows for placed sections show placed addresses. Rows for unplaced
sections use the section-local program counter. The generated-output footer
groups addressed bytes by their absolute image address.

The byte column and generated-output footer show resolved addresses for flat
assembly. When Hunk output is requested, supported address data shows
section-relative addends. Instructions show addends for relocations in
Hunk-selected sections.

In practice, the most common diagnostics in this area are placement mistakes:
- `.dsection has been removed; use .place/.pack with .output`
- `Section referenced by .output must be explicitly placed`
- `contiguous output requires adjacent sections` (gap diagnostic includes range)

## 7. Appendix: quick reference

This appendix is meant for scanning, not teaching. Use it when you already know
the feature you want and just need the exact directive name or operator form.

### 7.1 Directives

```
.org  .align  .region  .place  .pack  .section  .endsection  .cpu  .end
.fpu  .apollo  .assume
.encoding  .enc  .encode  .endencode  .cdef  .tdef  .edef
.byte  .db  .word  .dw  .long  .text  .null  .ptext  .ds  .emit  .res  .fill
.const  .var  .set
.if  .elseif  .else  .endif  .match  .case  .default  .endmatch
.for  .bfor  .endfor  .while  .bwhile  .endwhile
.struct  .endstruct
.ifdef  .ifndef  .include  .incbin
.module  .endmodule  .use  .linklib  .pub  .priv  .block  .endblock  .bend  .namespace  .endn  .endnamespace
.macro  .endmacro  .endm  .segment  .endsegment  .ends  .statement  .endstatement
.meta  .endmeta  .name  .version  .output  .endoutput  .list  .hex  .bin  .mapfile  .exportsections
.meta.name  .meta.version
.meta.output.name  .meta.output.<target>.name  .meta.output.list  .meta.output.hex  .meta.output.bin  .meta.output.fill
```

### 7.2 Assignment operators

```
=  :=  :?=  +=  -=  *=  /=  %=  **=  |=  ^=  &=  ||=  &&=  <<=  >>=  ..=  <?=  >?=  x=  .=
```

### 7.3 Scope behavior at a glance

The table below compresses the behavior described in Section 4.5 into a single
comparison so you can quickly answer "what kind of scope does this definition
create?" without rereading the full discussion.

| Construct | Definition lookup | Expansion form | Scope impact at call site | Notes |
|-----------|-------------------|----------------|----------------------------|-------|
| `.macro` | Namespace-aware (nearest `.namespace` first, then outer, then global) | Implicit `.block` ... `.endblock` wrapper | Body symbols are local to generated block | Invocation label attaches to generated `.block` line |
| `.segment` | Namespace-aware (same lookup as `.macro`) | Inline expansion (no implicit wrapper) | Body symbols resolve in caller scope | Use explicit `.block` in body if isolation is needed |
| `.statement` | Module keyword registry, flat across blocks/namespaces; `.use` controls imported keys | Inline expansion (no implicit wrapper) | Body symbols resolve in caller scope | Cannot be defined inside `.macro`/`.segment`; statement definitions are not nested |

For the implementation model, see the [package and CPU architecture](architecture/package-and-cpu-architecture.md),
[CPU-family extension guide](libopforge-cpu-family-extension-guide.md), and
[VM execution modes](libopforge-execution-modes-and-lockstep-guide.md).

## 8. Appendix: AmigaOS Hunk relocations

Hunk relocations are defined by the address fields actually emitted. Each
supported absolute-long address field carries one section base and an absolute
addend. The target section is recorded in `HUNK_RELOC32`. Multiple supported
fields can have independent relocations, even when they target the same section.

| Source spelling | Handling |
|---|---|
| `.long target`, `LEA target,A1`, `MOVE.L D0,target`, `ADDI.W #1,target`, `MOVEM.L target,D1/D3`, `CAS.W D0,D1,target`, `BFTST target{3:5}` | Bare symbol spelling is accepted for these qualified forms, with one absolute-long relocation. |
| `MOVE.B source+2,destination+4`, `MOVE.W source+2,destination+4`, `MOVE.L source+2,destination+4` | Both absolute address fields relocate independently, including independent addends. Rust and Native cover the two-address forms. |
| An instruction whose absolute address width is structurally ambiguous | Use explicit absolute-long notation, for example `(target).L` where that addressing form is allowed. The instruction's data-size suffix and an address operand's width are separate. |
| `MOVE.L #target+target,D1`, `MOVE.L (target,A0),D0` | Not representable by the supported executable absolute-long relocation for these shapes. Explicit width does not make an unsupported relocation valid. |

Within the supported absolute-long address forms, one section
address may carry an absolute addend: a literal, constant equate or struct-field
offset. `target+offset`, `offset+target` and `target-offset` retain the target's
`HUNK_RELOC32` record; the constant itself does not relocate. For example:

```asm
offset = 4
MOVE.L target+offset,D0
MOVE.L D0,target+offset
MOVE.L #target+offset,D1
```

`MOVE.L` immediate-to-data-register operands follow the same rule. A difference
between two addresses in the same section is absolute and needs no relocation.
Labels on `.section` and `.endsection` bind before the section transition.
An opening label uses the ambient address. A closing label uses the section's
end address and retains that section's relocation base.
The current address `$` inside a section carries that section's relocation base,
so `.long $` emits `HUNK_RELOC32` in Rust and the native assembler.
All operands of one data statement use its starting address: `.long $,$` emits
two equal addends with separate relocation records. Shared `.emit long,$,$`
follows the same rule. Same-section differences such as `$-label` are absolute;
different section bases do not cancel merely because their numeric offsets match.
Rust and the native assembler also support `$` in the supported
instruction address forms. `MOVE.L #$,D0` loads the instruction's starting address
and records its longword relocation; `BRA.W $` branches to itself with no Hunk
relocation. Package fixup fields may also combine a relative target with signed
literal constants. Multiple relative fields referencing the same source section
retain Hunk coverage; an unrelocated symbolic absolute field still rejects.
Absolute addends retain that address base, and same-section
differences are absolute. Each instruction captures its own starting PC, even
across reopened or mapped sections. The native Hunk path also supports
literal `.region` bounds and `.place` with power-of-two region, section and
placement alignment. Labels, `$`, branches and internal `.align` use placed
addresses; absolute-long relocation fields and fixup locations remain relative
to their canonical section. Hunk relocation offsets are emitted in ascending
order within each target group, including for mapped material.
Placement order is independent of output order.
Hunk reservation size retains the maximum extent seen during layout, which can
exceed the final initialized payload. Native supports up to 32 source section
slots, 16 regions, 16 placements and 16 segments in a Hunk image. `.pack` uses
the same placement rules as `.place`. Layout rejects when it exceeds the replay
limit. Flat placement checks its supported alignment rules separately.
The native explicit mapped logical-section Hunk path now
appends reachable imported blocks after concrete content, including reopened
concrete sections and BSS reservations. Mapped labels, data `$` and aliases use
the concrete segment identity and include its prefix in their addends and fixup
offsets. Mapped content follows the concrete maximum extent, with zero padding
when that extent exceeds its initialized payload. Layout traversals measure and
stabilize those prefixes; both assembly
passes retain statement order, including mutable symbols and readonly snapshots.
Native map configuration permits imports after concrete declarations and uses
up to 16 map rows. A single `map { lower -> app_lower, upper -> app_upper }`
clause may contain multiple pairs. The comma between pairs is optional. Empty
lists, trailing commas and duplicate logical keys reject. Logical fragments and
concrete sections share the 32 source section slots, so 16 disjoint pairs
use all slots. Configuration transfer and final classification share the same
map identities. Concrete mapping targets retain exact case during configuration
and replay (`code -> App` selects `App`); logical lookup retains its existing
case-insensitive identity. The path requires matching section kinds
and bounded layout stabilization; it does not promise general layout convergence.
The native assembler checks import coverage for each reached logical address.
A reference to an inner label can also reach its enclosing block entry. Unowned
bytes retain their section. Conflicting mappings for a reached address and
collisions between distinct reached logical sections reject. An implicit
same-name mapping can reopen a compatible concrete section in the root importer.
An explicit mapping to a slot declared logical rejects. When an explicit target
differs from the source only by case, each exact slot keeps its own extent.
Logical sections can reopen with consistent kind and alignment and can remain
unmapped when no selected artifact needs placement. Explicit CLI BIN, HEX and
S-record output include placed section payload and ambient-PC emissions;
unplaced section payload contributes no addressed bytes. Source `.output`
BIN/PRG selection still requires its selected sections to be placed, without
requiring placement of unrelated sections.

Readonly assignments in Rust and the native assembler retain their
relocation meaning: a readonly snapshot of `target+offset` remains an address,
while a snapshot of an absolute mutable value remains an absolute number. Later
changes to the mutable input do not alter the snapshot's value or relocation.
A snapshot of `$+offset` retains the value and section captured at its declaration.
Aliases to these values can be used in data and supported instruction operands;
same-section alias differences are absolute. Native supports a declaration before
its use that refers to a later label. Unresolved alias chains requiring more than
its two passes, or use before an unresolved alias's declaration, remain outside
that native subset. Unsupported address arithmetic hidden by aliases is rejected
for Hunk output by Rust and native address proofs. Position-based package
projections require an absolute value or one address in the current output
section; multiplying an address or mixing section bases does not supply that
proof. Flat binary output retains evaluated numeric arithmetic.

Expressions with multiple address bases, or a constant minus an address, cannot
be represented by `HUNK_RELOC32` and are rejected for Hunk output; flat binary
output still permits their evaluated numeric values.

The assembler does not infer a width for an ambiguous symbolic form. It
diagnoses the missing explicit address width or the unsupported relocation.
For absolute memory-to-memory moves, apply the rule to each operand separately;
two operands are not in themselves a reason for rejection.

The earlier engineering qualification matrix (which does not supersede current two-operand coverage) is in
[opForge-amiga-hunk-executable-completeness-spec-v0_3.md](opForge-amiga-hunk-executable-completeness-spec-v0_3.md).
