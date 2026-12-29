# **opForge** Reference Manual

<div class="cover">

<p class="cover-kicker">1.0.0-beta.1</p>

<p class="cover-subtitle">Assembly language, command-line tools,<br>and CPU-family reference</p>

<p class="cover-editions"><strong>PC edition</strong> · <strong>AmigaOS</strong></p>

</div>

## Introduction

**opForge** assembles source for several CPU families. This manual describes
version `1.0.0-beta.1`: the language, the command-line tools, and how to organize and build projects. It
assumes basic familiarity with assembly; the CPU appendices explain **opForge**’s
target notation, not how to program each processor.

**PC edition** means the builds for Windows, macOS, and Linux. The
**AmigaOS** build runs on a 68020-compatible system. The host is where
**opForge** runs. The target CPU is the processor it emits instructions for,
selected by `.cpu` in your source or by a command-line option. The installation steps below assemble 6502 code
on either host. Edition labels mark differences where they apply; they do
not imply that every language feature, output, or command-line option
behaves identically on both editions.

Start with [Install and assemble one file](#install-and-assemble-one-file).
Then use the [CLI guide](#1-using-the-cli) for common tasks, the
[language reference](#2-reading-and-writing-source) for source syntax, and
the [CLI and tooling reference](#9-cli-and-tooling-reference) for individual
options. For a particular term or directive, try the [index](#alphabetical-index).

## Contents

<div class="toc-grid">

**[Introduction](#introduction)**

- [Install and assemble one file](#install-and-assemble-one-file)
- [Set up editor support (PC)](#set-up-editor-support-pc)

**[1. Using the CLI](#1-using-the-cli)**

- [1.1 Select the target](#11-select-the-target)
- [1.2 Choose output or validate only](#12-choose-output-or-validate-only)
- [1.3 Build a project](#13-build-a-project)
- [1.4 Read a diagnostic](#14-read-a-diagnostic)
- [1.5 Coming from another assembler?](#15-coming-from-another-assembler)

**[2. Reading and writing source](#2-reading-and-writing-source)**

- [2.1 Anatomy of a source line](#21-anatomy-of-a-source-line)
- [2.2 Labels and references](#22-labels-and-references)
- [2.3 Local scopes](#23-local-scopes)
- [2.4 Namespaces and name lookup](#24-namespaces-and-name-lookup)
- [2.5 Operand notation](#25-operand-notation)
- [2.6 Target selection and end of source](#26-target-selection-and-end-of-source)

**[3. Values, symbols, and expressions](#3-values-symbols-and-expressions)**

- [3.1 Integer literals and bases](#31-integer-literals-and-bases)
- [3.2 Strings, escapes, and booleans](#32-strings-escapes-and-booleans)
- [3.3 Constants, variables, and assignments](#33-constants-variables-and-assignments)
- [3.4 Operators, precedence, and conditional expressions](#34-operators-precedence-and-conditional-expressions)
- [3.5 Ranges, lists, and compile-time builtins](#35-ranges-lists-and-compile-time-builtins)
- [3.6 Struct definitions and size queries](#36-struct-definitions-and-size-queries)

**[4. Emitting bytes](#4-emitting-bytes)**

- [4.1 Program counter and alignment](#41-program-counter-and-alignment)
- [4.2 Numeric data and byte order](#42-numeric-data-and-byte-order)
- [4.3 Strings and text encoding](#43-strings-and-text-encoding)
- [4.4 Binary inclusion, reservations, and fill](#44-binary-inclusion-reservations-and-fill)

**[5. Assembly-time decisions](#5-assembly-time-decisions)**

- [5.1 Conditional assembly and symbol presence](#51-conditional-assembly-and-symbol-presence)
- [5.2 Match expressions](#52-match-expressions)
- [5.3 Repetition and scoped loops](#53-repetition-and-scoped-loops)
- [5.4 Forward values and layout-dependent decisions](#54-forward-values-and-layout-dependent-decisions)
- [5.5 Guards, errors and warnings](#55-guards-errors-and-warnings)

**[6. Extending the language](#6-extending-the-language)**

- [6.1 Macros and segments](#61-macros-and-segments)
- [6.2 Parameters, substitution, and name lookup](#62-parameters-substitution-and-name-lookup)
- [6.3 Structured macro bodies](#63-structured-macro-bodies)
- [6.4 Macro-local bindings and capture validation](#64-macro-local-bindings-and-capture-validation)
- [6.5 Statement patterns and typed operands](#65-statement-patterns-and-typed-operands)
- [6.6 Scope and expansion rules](#66-scope-and-expansion-rules)

**[7. Organizing a project](#7-organizing-a-project)**

- [7.1 Textual includes](#71-textual-includes)
- [7.2 Modules and root input](#72-modules-and-root-input)
- [7.3 Importing modules with `.use`](#73-importing-modules-with-use)
- [7.4 Module configuration and resolution order](#74-module-configuration-and-resolution-order)
- [7.5 Root metadata and project defaults](#75-root-metadata-and-project-defaults)

**[8. Placing, linking, and writing output](#8-placing-linking-and-writing-output)**

- [8.1 Named sections](#81-named-sections)
- [8.2 Regions, placement, and section maps](#82-regions-placement-and-section-maps)
- [8.3 Output specifications](#83-output-specifications)
- [8.4 Flat images, load addresses, maps, and listings](#84-flat-images-load-addresses-maps-and-listings)
- [8.5 Hunk executables and libraries](#85-hunk-executables-and-libraries)

**[9. CLI and tooling reference](#9-cli-and-tooling-reference)**

- [9.1 Command-line options](#91-command-line-options)
- [9.2 **AmigaOS** packages, progress, and incremental builds](#92-amigaos-packages-progress-and-incremental-builds)
- [9.3 Formatter modes and configuration](#93-formatter-modes-and-configuration)
- [9.4 Diagnostics and exit status](#94-diagnostics-and-exit-status)

**[A. Quick reference](#a-quick-reference)**

**[B. Intel 8080, 8085, and Z80](#b-intel-8080-8085-and-z80)**

**[C. MOS 6502 family](#c-mos-6502-family)**

**[D. Motorola 6800 family](#d-motorola-6800-family)**

**[E. Motorola 68000 family](#e-motorola-68000-family)**

**[F. RISC-V RV32IM](#f-risc-v-rv32im)**

**[G. AmigaOS Hunk symbolic operands and relocations](#g-amigaos-hunk-symbolic-operands-and-relocations)**

**[H. Architecture and package authoring](#h-architecture-and-package-authoring)**

- [H.1 What belongs to which layer](#h1-what-belongs-to-which-layer)
- [H.2 The assembly workflow on both hosts](#h2-the-assembly-workflow-on-both-hosts)
- [H.3 How a family, CPU, and dialect resolve an instruction](#h3-how-a-family-cpu-and-dialect-resolve-an-instruction)
- [H.4 The VM boundary and instruction semantics](#h4-the-vm-boundary-and-instruction-semantics)
- [H.5 How CPU support packages are loaded](#h5-how-cpu-support-packages-are-loaded)
- [H.6 Registry interfaces and package authoring](#h6-registry-interfaces-and-package-authoring)

**[Alphabetical index](#alphabetical-index)**

</div>

## Install and assemble one file

### Install the **PC edition**

Extract the archive for your platform from [GitHub Releases](https://github.com/pig-games/opForge/releases).
Keep the extracted directory together. The standard PC archive contains:

```text
opforge-<version>-<platform>/
    opforge                  # opforge.exe on Windows
    opforge-lsp              # opforge-lsp.exe on Windows
    libopforge.so            # shared library; name varies by platform
    opforge.h
    README.md
    LICENSE
```

The shared library is `libopforge.so` on Linux, `libopforge.dylib` on macOS,
and `opforge.dll` on Windows. The Windows archive also contains an import library (`opforge.dll.lib` or
`opforge.lib`). The shared library, header, and import library are for
embedding. The standard binaries do not require a separate CPU support
folder. Add the extracted directory to PATH or invoke the executable by its
full path. To build from a source checkout, follow the [build instructions](../README.md).

### Install on **AmigaOS**

Extract the `opforge-<ref>-amigaos-m68k.lha` release archive with LhA and
double-click **Install-opForge** in the extracted drawer. Choose an install
drawer for the assembler and its CPU support files. The installer copies
the matching runtime library to `LIBS:`. Open `documentation/opForge.guide`
in MultiView to browse the manual and its alphabetical index.

The installer also keeps `support/compat/mot.i` and the
[Motorola migration guide](motorola-source-migration.md) in the chosen
drawer. For a Motorola source project outside that drawer, add the
installed compatibility directory with `-M`. See [`.syntax`](#syntax-experimental).

For a manual installation, transfer the matching executable, runtime library, and **whole**
`cpu-support/` tree together. The deployable part of the default
[**AmigaOS** build](../native/README.md) has this shape:

```text
opforge-amigaos/
    opforge
    libs/
        opforge.library
    cpu-support/
        <family>/
            common.opn
            <cpu>.opn        # one per canonical CPU in that family
        ...
```

Keep `cpu-support/` next to `opforge`. From the transferred directory, install
the library:

```text
Copy libs/opforge.library LIBS:
```

Then run the assembler from that directory, qualify its path, or add that
directory to your AmigaDOS command path. Keep each release’s library and
CPU support files with the executable it was built for. The standalone
builder option changes the library deployment; see the linked **AmigaOS** build
instructions if you choose that profile.

### Assemble and inspect one file

Save this as `hello.asm` in your working directory:

```asm
    .cpu 6502
    .org $1000
    lda #$2a
    rts
```

**PC edition**:

```sh
opforge --bin hello.bin hello.asm
```

On Windows use `opforge.exe` (or `.\opforge.exe` in PowerShell when it is
in the current directory and not on PATH).

**AmigaOS**:

```text
opforge -i hello.asm --bin hello.bin
```

The raw binary contains the three bytes `A9 2A 60`. It has no load-address
header; `.org $1000` sets the address used during assembly. See
[selecting a target](#11-select-the-target) and [output formats](#83-output-specifications)
for the next steps.

## Set up editor support (PC)

The PC archive supplies the language server, `opforge-lsp` (Windows:
`opforge-lsp.exe`). An editor needs a separate LSP client. The
[VS Code reference client](../clients/vscode/README.md) is in the source
checkout, not in the PC archive.

1. On the [**opForge** Releases page](https://github.com/pig-games/opForge/releases),
   download **Source code (zip)** for the same release as your PC archive,
   or use an **opForge** Git checkout at that release tag. With Node.js and npm
   installed, open a terminal in the extracted **opForge** source tree’s
   `clients/vscode` directory. Run `npm install` and `npm run compile`.
   This builds only the VS Code client. You do not need to build **opForge**.
2. From that directory, run `code --extensionDevelopmentPath="$PWD"` in
   a POSIX shell, or `code --extensionDevelopmentPath="$($PWD.Path)"` in
   PowerShell. This starts an Extension Development Host with the compiled
   reference client. If the matching client has been packaged separately
   as a VSIX, use VS Code’s **Extensions: Install from VSIX** command instead.
3. In the editor host, open the folder containing `hello.asm`. Set
   `opforgeLsp.serverPath` to the absolute path of the extracted server,
   including `.exe` on Windows. The reference client starts it over stdio;
   do not launch the server in a separate terminal. In VS Code’s Output panel,
   choose `opforge-lsp-debug` to see which server path the client resolved.
4. Open `hello.asm` in **opForge** language mode. Replace `#$2a` with
   `#missing_value`. After the validation delay, the Problems panel should
   report that `missing_value` was not found. Restore `#$2a` and the diagnostic
   should clear. With the default settings, saving also requests validation.

Example workspace settings on Windows (forward slashes avoid JSON escaping):

```json
{
  "opforgeLsp.serverPath": "C:/tools/opforge/opforge-lsp.exe"
}
```

For a larger project, configure `opforgeLsp.roots` for the entry files or
directories to validate, and set `opforgeLsp.includePaths`,
`opforgeLsp.modulePaths`, `opforgeLsp.defines`, and `opforgeLsp.defaultCpu`
as needed to match the build. There is no separate assembler executable setting
to configure: the server validates in process.

For a Motorola project, set `opforgeLsp.defaultSyntax` to match
`--syntax`; a file's `.syntax` header still wins. Set
`opforgeLsp.outputFormat` to `hunk-object` for builds that request
`--hunk-object`, and list any selected `HELPER=NAME` mappings in
`opforgeLsp.syntaxAliases`. This gives validation and statement previews the
same implicit CODE section and aliases as the build, without writing outputs.

Use **Convert selection to opForge notation** for supported source edits.
For a supported statement call, use **Expand statement in place** to review
the expansion before applying it to the open buffer. The command palette
also offers expansion for a selection or the whole file. A blocked candidate
prevents the batch from applying; applying does not save the file or
change its syntax header or imports. With Hunk objects, **Go to Definition**
on an external reference follows the matching exact-case export, an allowed
absolute definition, or the `.extern` declaration if the linker resolves it.
See the [VS Code client guide](../clients/vscode/README.md#expanding-statements).

## 1. Using the CLI

### 1.1 Select the target

Use `--cpu ID` to select the initial target or put `.cpu ID` in source.
An executed source directive can change the target after invocation. With no
CPU selection or configured default, the fallback is 8085. The host
and target need not be the same: the **AmigaOS** assembler can assemble
6502 source when the matching target package is available. See [target selection in source](#26-target-selection-and-end-of-source)
and the CPU-family appendices for selectors and operand notation.

### 1.2 Choose output or validate only

Use an explicit output option such as `--bin hello.bin`, or request an
artifact in source. On PC, `opforge hello.asm` just validates this
example: it has no source output request. `-o` sets the base name for
requested artifacts but does not request one. See [output specifications](#83-output-specifications)
and [the option reference](#91-command-line-options).

### 1.3 Build a project

The CLI option `-i` (`--infile`) selects the entry file or its enclosing
folder. For example, `opforge -i src` selects `src/main.asm` if it is the
folder’s only eligible entry file. A single positional path is shorthand:
`opforge src`. See [input options](#91-command-line-options) for folder
entry names and edition differences.

The entry file’s directory is the default search root for modules and a
fallback for textual includes. `-M DIR` adds a module search root;
`-I DIR` adds an include search root. `-D NAME[=VALUE]` defines a
preprocessor name. See [modules and root input](#72-modules-and-root-input)
and [textual includes](#71-textual-includes).

### 1.4 Read a diagnostic

Start with the reported path and line. PC diagnostics can also highlight
the operand or directive that failed. When an error comes from an include or
macro, use the location, not just the entry file. See [diagnostics and exit status](#94-diagnostics-and-exit-status).

### 1.5 Coming from another assembler?

- **Choose the target and the source notation separately.** `.cpu` selects the instruction set and its operands. For a supported 68k project, `--syntax mot` makes Motorola notation the build default. Put `.syntax opforge` at the top of a file you have converted. See [source notation and target selection](#26-target-selection-and-end-of-source).
- **Names have scope.** Bare labels are idiomatic; use `.block` for local names and `.namespace` for explicitly qualified names. See [labels](#22-labels-and-references), [blocks](#23-local-scopes), and [namespaces](#24-namespaces-and-name-lookup).
- **Importing is not including.** `.include` inserts source in the current context; `.use` resolves a module and makes its interface available. See [textual includes](#71-textual-includes) and [modules](#72-modules-and-root-input).
- **Sections, placement, and files are separate.** Emit into sections, place them when required, then choose which sections and format go in each artifact. On PC, a build that requests no output validates without writing an artifact. See [placement](#82-regions-placement-and-section-maps), [output specifications](#83-output-specifications), and [CLI options](#91-command-line-options).
- **Macros and segments insert source at assembly time.** A `.macro` opens its own scope; a `.segment` expands in the caller’s scope. A `.statement` defines a syntax pattern. See [macros and segments](#61-macros-and-segments), [structured bodies](#63-structured-macro-bodies), and [statement patterns](#65-statement-patterns-and-typed-operands).

## 2. Reading and writing source

### 2.1 Anatomy of a source line

A line can contain a label, a mnemonic or directive and its operands, and a
comment. A semicolon outside a quoted literal starts a comment. Core
directives and ordinary macro calls start with a dot. CPU instructions
use mnemonics from the selected family. By convention, labels start at
the left margin, and instructions and directives are indented. A family
can also provide aliases such as the 68000 spelling `dc.b` for `.byte`.

```asm
    .cpu 6502
    .org $1000
start
    lda #$2a      ; Load the immediate value $2a into A
    bne start
```

### 2.2 Labels and references

A symbol is a name bound to a value. An address label names the current location. Instructions and data can
reference a label before or after its definition where the expression can
be resolved during assembly. A label's scope determines where it is visible.
In idiomatic **opForge** source, write labels without a trailing colon. A
bare label needs column one. An adjacent colon also identifies a label
after indentation. For example, `    start: .byte 1` and `start .byte 1`
define the same label. Keep the colon attached to the name. An indented
bare word still occupies the instruction position.

### 2.3 Local scopes

Scopes provide symbol namespacing and are introduced by `.block` or `.namespace`.
Both create hierarchical namespaces where symbols are qualified by their
enclosing scope names, but they differ in naming requirements.

#### `.block`, `.endblock`, `.bend`

`.block` creates a scope that is either named by a label or anonymous.
`.endblock` and its alias `.bend` close the scope.

Examples:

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

### 2.4 Namespaces and name lookup

#### `.namespace`, `.endnamespace`, `.endn`

`.namespace` creates a named scope. Its name is specified as an operand or
as a label. `.endnamespace` and its alias `.endn` close the scope.

A dotted name opens a path relative to the enclosing scope. Each component
participates in name lookup. One closing directive ends the whole path.
For example, `.namespace outer.inner` reopens the two nested scopes below.

```
; Name as operand
        .namespace outer
        .namespace inner
VAL     .const 9
        .endn           ; or .endnamespace
        .endnamespace

; Reopen the same path with a single directive
        .namespace outer.inner
        .byte VAL       ; emits 9
        .endn

; Name via label
utils   .namespace
helper  .const 1
        .endn
```

#### Qualified names

A bare name such as `VAL` is resolved through the enclosing scopes. A
qualified name uses dots to identify the scope that owns the name. The
path can pass through nested blocks and namespaces and can begin with
a module ID or an [import qualifier](#73-importing-modules-with-use).
Module qualification does not make private names visible.

Both `.block` and `.namespace` can be nested and mixed:

```
OUTER .block
INNER .block
VAL   .const 5
.endblock
.endblock

        .word OUTER.INNER.VAL   ; qualified access from outside
```

In module `app`, the full name of that constant is `app.OUTER.INNER.VAL`.
The relative form `OUTER.INNER.VAL` is sufficient where lookup can find
that scope. A qualifier introduced by `.use` can stand in for the imported
module ID.

For example, after `.use library as lib`, `lib.SIZE` refers to a public
symbol and `.lib.EMIT 13` calls a public macro. The leading dot marks the
macro call; the qualifier is still `lib`. Neither qualified reference
requires a selective import of its bare name. In a reference such as
`lib.saved.value`, `lib.saved` identifies the imported instance and
`value` selects its [struct member](#36-struct-definitions-and-size-queries).

#### Enum-like named constants

A namespace can group numeric constants under qualified names. It does not
create an enum type, assign member values, or enforce distinct values.

Example: this version of the `UiTag` pattern from
[EditorPane](../examples/structured_ui/editor.asm) emits the byte `01`.

```asm
        .namespace UiTag
closeNode .const 0
openNode  .const 1
        .endnamespace

        .byte UiTag.openNode
```

#### Symbol resolution

Symbol lookup searches in this order:
1. Current scope
2. Parent scopes (innermost to outermost)
3. Global scope

Inner scope symbols shadow outer symbols with the same name.
Forward scalar references obey this rule too: a local definition later in the
block takes precedence over an already-defined outer symbol. Dotted paths also
search relative to the current and parent scopes before the global spelling.
Imported aliases and full imported module paths select the imported binding first, even
if a local scope has the same name. Missing, private or ambiguous imported targets
do not fall back to a local binding. Blocks and namespaces must be closed before
`.end` or the end of the source; an unfinished scope is an error.

The **AmigaOS** assembler limits qualified declaration names to 255 bytes. A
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

### 2.5 Operand notation

An operand can be a register, an expression, or a target addressing form.
`#` marks immediate values in dialects that use it, as in 6502 `lda #$2a`.
The Z80 writes `ld a,2ah` without `#`. Parentheses and punctuation in an
operand can belong to the CPU's addressing syntax rather than to the shared
expression grammar. See [B. Intel 8080, 8085, and Z80](#b-intel-8080-8085-and-z80), [C. MOS 6502 family](#c-mos-6502-family), [D. Motorola 6800 family](#d-motorola-6800-family), [E. Motorola 68000 family](#e-motorola-68000-family), [F. RISC-V RV32IM](#f-risc-v-rv32im).

### 2.6 Target selection and end of source

#### `.syntax` (experimental)

Use `.syntax mot` or `.syntax opforge` once before the first statement of
a physical source file. Blank lines and comments may precede the header.
Unmarked files use the build default, including files reached through an
include. Returning to the caller restores its notation. A template body
keeps the notation of its definition.

The Motorola adapter runs only with a 68000-family CPU and `mot` notation.
It accepts a checked subset of vasm source alongside opForge modules,
sections and output declarations. Source notation is independent of CPU,
package dialect and output format.

On **AmigaOS**, use the matching [`mot.i`](../support/compat/mot.i) from the
installer. If you chose the default install drawer, pass
`-M "SYS:opForge/support/compat"`; substitute your actual drawer if you
chose another. A project can also keep the matching file beside its entry
source. The [AmigaOS subset](motorola-source-migration.md#native-subset)
automatically imports `INCLUDE`, `INCBIN`, `EVEN`, `CNOP` and the byte,
word and long forms of `DC`, `DCB` and `DS`. Both editions support selected
DevPac macros, conditionals, repetitions, SDK helpers, section declarations,
`INCLUDE` lookup through `-I` and explicit instruction aliases. On AmigaOS
use `--syntax mot` or a file header. Declare [case-distinct SDK equates](motorola-source-migration.md#case-sensitive-sdk-names-on-amigaos)
before use and match their spelling exactly. `XDEF` and `XREF` work with
[standalone CODE objects](#standalone-hunk-objects).

The Desktop adapter automatically provides the standard `compat.mot`
statements for signed and symbolic `DC.B/W/L` lists, checked alignment,
`DS.B/W/L` storage and name lists for `XDEF` and `XREF`. Size-changing
aliases require an explicit import, `--syntax-alias` or the
`--syntax-optimizations vasm-speed` preset. `XDEF` and `XREF`
use [`.export` and `.extern`](#standalone-hunk-objects) for object output.
Quoted `INCLUDE` and `INCBIN` paths resolve beside the caller. If the file
is missing there, the checked `INCLUDE` statement also accepts a unique
match in the `-I` directories. On Desktop an active
[`INCDIR` with explicit search roots](motorola-source-migration.md#desktop-source-forms)
enables the same fallback for checked `INCBIN` calls in that file. Desktop
also accepts positive literal products for `DS` counts and Latin-1 bytes
in Motorola comments with a 68k build CPU. The adapter also recognizes
selected `EQU`, `SET`, local labels, conditionals, repetitions and positional
macros. `IFD` and `IFND` test earlier active module-level declarations in the
current pass. Desktop also detects preprocessor substitutions of a simple
name. Use `.ifdef` and `.ifndef` for portable preprocessor tests. The
[SDK and instruction helpers](motorola-source-migration.md#instruction-and-sdk-helpers)
include field offsets, bit masks, enumeration values and explicit short
branch aliases.

To migrate one file at a time, keep `--syntax mot` as the build default and
mark converted files with `.syntax opforge`. For example, on the **PC edition**,
put these lines in `main.s`:

```asm
.syntax opforge
.include "legacy.i"
.byte $07
```

Leave `legacy.i` unmarked and give it a Motorola `INCLUDE`:

```asm
    INCLUDE "data.i"
```

Put `.byte $23` in `data.i`, in the same directory. With
`opforge --no-env --cpu 68000 --syntax mot --bin out.bin main.s`, the result
is `23 07`. The unmarked include uses the build default, and the converted
entry retains `opforge` when control returns.

The [Python migration tool](motorola-source-migration.md#verify-a-batch-from-python)
can preview checked statement expansions. With `--verify-binary`, it prints a
diff only when the original and expanded versions produce the same flat binary,
including gaps. It does not write the file or compare Hunk relocations and symbols.

On both editions the shared [`mot.i`](../support/compat/mot.i) statements
translate `SECTION name,CODE`, `DATA` or `BSS` with optional `_C` (Chip)
or `_F` (Fast) suffixes. Indent the call and leave no spaces around the
comma. Each overload calls the private `MotSwitchSection` segment.
That segment checks `__mot_section_open` and emits
`.endsection` if the previous Motorola section is open. It sets the flag
and opens the next section. For `SECTION gfx,DATA_C` the opening line is
`.section gfx,kind=data,memory=chip,autoclose`.

Reserve `__mot_section_open` for `mot.i`. Its `:?=` initializer runs once
per module per pass in this profile, including in an expanded statement.
An include can switch sections. An inactive branch leaves the flag and
section unchanged. The `autoclose` option requires an active source adapter
or its checked statement expansion. It closes the last section at module
end or root EOF. It does not close a section on the next open.

**Mixing Motorola `SECTION` and manual `.endsection` is unsupported.**
This includes switches expanded with `autoclose`. A successful assembly
does not guarantee correct placement for mixed boundaries. If you need
explicit closes, use matching `.section` and `.endsection` blocks throughout
the sequence and in any included files.

`DS.B/W/L` reserves uninitialized space in BSS and writes zeros elsewhere.
`DCB` always initializes data. See the [Motorola migration guide](motorola-source-migration.md#explicit-section-placement)
for the accepted operands and limits.

#### `.cpu`

The `.cpu` directive selects the active instruction set, operand rules, and any
family-specific assembler behavior. The accepted identifiers are easiest to
read when grouped by CPU family. CPU identifiers are case-insensitive, and the
same canonical names and registered aliases are accepted by both `.cpu` and the
CLI `--cpu <ID>` option.

On **AmigaOS**, a selected `.cpu` can load another target from the same CPU-support
package build. The switch applies to following statements and persists when an
include or macro returns. A flat `.if`, `.match` or `.while` can select a different
CPU when preparation can evaluate its guard, including guards that read the live
PC. A `.for` with a known count can switch targets during its iterations. Skipped
arms and zero-iteration loops leave the active CPU unchanged.

The **AmigaOS** assembler can also change targets in a flat `.match` with a forward selector
that sizing can resolve. Preparation retains the branch when its arms have
no file actions. Source syntax still binds under the preparation CPU. The
selected `.cpu` takes effect during sizing and emission, including for the
byte order of later data.
Rebuild the executable and regenerate external packages together as a matching set.

#### `.end`

Use `.end` to end the assembly source.

## 3. Values, symbols, and expressions

### 3.1 Integer literals and bases

Integer literals are supported in several formats:
- Decimal: `123`
- Hex: `$1234` or `1234h`
- Binary: `%1010` or `1010b`
- Octal: `17o` or `17q`

Underscores are allowed for readability (`$12_34`).

`$` by itself evaluates to the current address.

### 3.2 Strings, escapes, and booleans

Strings are delimited by `'` or `"`. Data directives encode string operands
using the active text encoding (default `ascii`). See
[encoding selection](#encoding-enc) and [encoding definitions](#encode-endencode).

#### `.byte` with string operands

String operands may be combined with numeric operands in a
[`.byte` directive](#byte-db-dcb). Each string contributes its encoded
bytes without a terminator. Numeric operands are emitted separately.

Example: the string contributes its five encoded bytes; the second operand
supplies the zero byte.

```
.byte "HELLO", 0
```

Strings accept the following escape sequences:

```
\n  \r  \t  \0  \xHH
```

Any other escape sequence inserts the escaped character as-is.

Logical operators treat non-zero as true. Logical operators return `0` or `1`.

### 3.3 Constants, variables, and assignments

An assignment can be indented, including a compound assignment. The
operator identifies the name on the left. Both `count:=3` and `count := 3`
assign a variable. The same indentation rule applies to name-first
`.const`, `.var`, `.set`, `.macro` and `.segment` declarations.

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

#### `.const`, `.var`, `.set`

`.const` and `.var` mirror `=` and `:=` semantics; `.set` is an alias for `.var`.
A declared symbol cannot switch between read-only and mutable ownership, including
when a conditional declaration is first reached on a later assembly pass.
Whitespace before `:=` or `:?=` is optional. This does not change the
interpretation of an explicit label colon.

For example, `n:=1` is a mutable assignment, not a label followed by
immutable `=`; `entry: .byte 1` uses an explicit label colon.

Numeric scalar assignments retain their signed expression value. Mutable
assignments and arithmetic compound updates use the same scalar meaning.
Address labels remain unsigned, and data and address outputs apply their
own width rules.

For `n = -17`, the expressions `n / 7` and `n % 7` evaluate to `-2` and
`-3`. The positive constant `$ffffffff` is distinct from `-1`.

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

### 3.4 Operators, precedence, and conditional expressions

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

#### Conditional operator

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

### 3.5 Ranges, lists, and compile-time builtins

Compile-time expressions support the following compound forms:

- Ranges: `start..end`, `start..=end`, optional step `:step`.
- Lists: `{expr, expr, ...}`.
- Indexing: `value[n]` for ranges, lists, and strings. Indices start at zero.
- Member access: `value.field` when a struct type is associated with the value.
- Typed struct literals: `TypeName { field: expr, ... }`.

List elements must have a scalar projection: numbers, addresses, and retained
loop records are supported; nested lists or ranges as list elements are rejected.
Indexing preserves a retained record's members and an address's section identity.
Iteration instead binds the element's signed 64-bit scalar projection, without
members or relocation identity.

Strings can be stored in compile-time symbols. String indexing returns a byte
value, and `==` and `!=` compare decoded bytes. Text encoding is applied when
a string is emitted.

Dotted-name resolution order is:
1. exact dotted symbol lookup in the normal symbol namespace/scope;
2. typed member fallback (`base.field`) when no exact dotted symbol exists and `base` is struct-typed.

#### `.len`

`.len(expr)` reports the number of elements in a range or list and the number
of decoded bytes in a string. For a [struct type](#36-struct-definitions-and-size-queries),
it returns the byte size.

Example: list indexing selects the second element and the length query counts
the four values in the stepped range.

```
vals = {1, 2, 3}
.byte vals[1]          ; $02: second list element
.byte .len(0..=6:2)   ; $04: four elements (0, 2, 4, 6)
```

#### `.split`

`.split(text, separator)` returns a list of strings. The separator is literal
and nonempty. Leading, repeated, and trailing separators preserve empty
fields; a string with no occurrence produces one field, even when the input
is empty. Indexing the result retains the string elements. Iteration over
those strings uses a range of indices and indexes the list in the loop body.

```asm
parts = .split("LIBS:dos.library", ":")
.if parts[0] == "LIBS"
    .null parts[1]
.endif
```

Example: splitting at the colon yields `"LIBS"` and `"dos.library"`. The
conditional emits the second field with its zero terminator.

### 3.6 Struct definitions and size queries

#### `.struct`, `.endstruct`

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

`.len(Point)` returns the total byte size of the type. The same query works
through a typed alias. Use it as the count for a byte reservation in a BSS section.

```asm
pointStorage .res byte, .len(Point)
```

A labeled `.bfor` with a struct layout emits records. Here `points[1]`
selects the second record (indices start at zero), and `.x` and `.y` select
the addresses of its fields.

```asm
    .cpu 6502
    .org $1000
points .bfor i in 0..=1
x   .byte i
y   .byte i + 10
    .endfor

    .word points[1].x     ; address $1002, not the byte $01 stored there
    .word points[1].y     ; address $1003, not the byte $0B stored there
```

The two records emit `00 0A 01 0B`. The two `.word` directives then emit the
field addresses in 6502 byte order: `02 10 03 10`.

By contrast, a typed struct literal is an assembly-time value. Assigning one
to a symbol emits no storage; accessing a field gives its value, not an address:

```
Point .struct
x .byte ?
y .byte ?
.endstruct

p0 .const Point { x: 24, y: 50 }
p1 .var   Point { x: 40, y: 60 }
.byte p0.x, p1.y             ; emits $18, $3C (24, 60)
p1 .set Point { x: 41, y: 61 }
```

The final `.set` makes `p1.y` equal to 61 for subsequent expressions; it
does not change the bytes emitted by the preceding `.byte`.

Struct literal validation rules:
- struct type must exist;
- fields must be declared on the struct type;
- all fields must appear exactly once (no missing or duplicate fields).

Field names are case-insensitive; their order in a literal is unrestricted.
Instances retain their values when copied to another symbol. Instances are not
implicit numbers and do not support `.len`. A scalar directive can
interpret the original struct name as the type's byte size. Assignments
preserve the type; typed aliases and compound expressions do not convert it
implicitly. `.len` explicitly returns the byte size of the type or its alias.

For example, `.byte Point` uses the original type's size as the value to emit.

Member resolution keeps a unified namespace:
- exact dotted symbols are resolved first;
- typed member access fallback is applied only when no exact dotted symbol exists.

Reference example:
[examples/struct_literal_instance_basic.asm](../examples/opcore/struct_literal_instance_basic.asm)

## 4. Emitting bytes

### 4.1 Program counter and alignment

```
.org $1000
* = $2000
.align 16
```

Both directives apply to the current emission target, global or section-local.

#### `.org`

`.org` and `* =` set the program counter to the given address.

#### `.align`

```asm
.align boundary
.align boundary, fill
.align boundary, fill, offset
```

Advance to the first address at or after the current address whose remainder
on division by `boundary` equals `offset`. The boundary must be a positive
power of two. The offset defaults to zero and must be in `0..boundary`
(exclusive of the boundary). An address that already satisfies the request
needs no padding. The assembler still checks every operand.

With one operand, `.align` advances the location counter. An internal gap in a
flat binary takes the output fill setting, and a trailing gap can disappear.
With an explicit fill byte (0 through 255), the assembler emits initialized
bytes, including at the end of the output. Use the one-operand form in BSS.
Use a literal fill byte for relocatable Hunk output.

AmigaOS also supports all three forms in compiled modules. Use operands
that remain constant when the module moves. The linker recalculates the
padding at the final address, even when the original address needed none.

```asm
.org $1000
.byte $11
.align 2, 0          ; emit 00 at $1001
.align 4, $ff, 2     ; already at $1002
.byte $22
.align 4, $ff, 2     ; emit FF FF FF to reach $1006
```

The example emits `11 00 22 FF FF FF` independently of `--fill`.
Put a label on its own line **after** the directive to name the aligned
address. When upgrading, use matching assembler and editor builds. Older
Desktop builds could ignore extra operands on `.align`.

### 4.2 Numeric data and byte order

By default, scalar `.byte`, `.word` and `.long` operands retain their low 32 bits.
Multi-byte scalar data uses the byte order of the active target.
`--Werror` treats warnings as a failure after writing the requested outputs.

#### `.byte`, `.db`, `dc.b`

```
.byte expr[, expr...]
.db expr[, expr...]
dc.b expr[, expr...]         ; 68000 dialect spelling
```

`.byte` warns when the converted value exceeds 255 and still emits the low
byte. Every following operand is processed. String operands use the active
text encoding.

Example: `.byte -1,256,3` emits `FF 00 03` with two warnings.

#### `.word`, `.dw`, `dc.w`

```
.word expr[, expr...]
.dw expr[, expr...]
dc.w expr[, expr...]         ; 68000 dialect spelling
```

Scalar operands retain their low 16 bits without a truncation warning.

#### `.long`, `dc.l`

```
.long expr[, expr...]
dc.l expr[, expr...]         ; 68000 dialect spelling
```

Scalar operands retain their low 32 bits without a truncation warning.

#### Checked data fields

On Desktop and AmigaOS, wrap the whole operand list in `.checked(...)` to reject values
that would lose bits. It works in ordinary source and template bodies.

```asm
    .byte .checked("Hi", -1, 255)
    .word .checked(-32768, 65535)
    .long .checked(-2147483648, $ffffffff)
```

The accepted ranges are −128 through 255, −32768 through 65535 and
−2147483648 through 4294967295. Each field is checked before narrowing.
Forward expressions are checked when their values settle. A valid negative
byte emits its low eight bits without a truncation warning. Only the byte
form accepts nonempty string literals. It uses their decoded bytes, like
`List<byte>`, independently of the active text encoding.

Use `.checked` as the only operand of the data directive. It needs the
field width and cannot be used as a scalar function. A checked long keeps
the relocation of each address in the list. For an unresolved external in a
Desktop Hunk object, the assembler checks the addend. The linker determines the final address.
Ordinary scalar contexts, unsupported combinations of bases and narrower
external fields still reject unresolved imports.

#### `.emit`

```
.emit unit, expr[, expr...]  ; unit = byte|word|long or numeric size
```

Selects an emission unit explicitly. For `word`, the unit size follows the
current CPU word size. Values outside the selected unit after low-32-bit
scalar conversion are errors. Not permitted in `kind=bss` sections.

### 4.3 Strings and text encoding

#### `.text`

`.text string_expr[, string_expr...]` emits evaluated strings using the
active text encoding.

#### `.null`

`.null string_expr` emits an encoded string followed by one zero byte.
Encoded input already containing a zero byte is an error.

#### `.ptext`

`.ptext "string"` emits the encoded string length as one byte, followed by
the encoded bytes. The encoded length may not exceed 255 bytes.

#### `.encoding`, `.enc`

```
.encoding name
.enc name
```

Select the active encoding. Built-in encodings are `ascii` (default) and
`petscii`. The alias `.enc` is equivalent to `.encoding`.

#### `.encode`, `.endencode`

```
.encode name[, base]
.endencode
```

`.encode` begins an encoding-definition scope and activates the named
encoding. With `base`, it clones that encoding into `name` before applying
new definitions. `.endencode` closes the scope and restores the previous
encoding. `.cdef`, `.tdef`, and `.edef` are valid only inside this scope.

#### `.cdef`

`.cdef start, end, value` maps the inclusive source-byte range to consecutive
output bytes beginning at `value`.

#### `.tdef`

`.tdef chars, value[, value...]` maps bytes from a source string.
`.tdef "abc", 32` maps sequentially from 32.
`.tdef "abc", 1, 2, 3` supplies one value per character.

#### `.edef`

`.edef pattern, replacement[, replacement...]` defines escape substitutions
applied before byte mapping. The longest matching escape wins.

**opForge** follows 64tass-style encoding-definition directives. String operands
of both `.byte` and `.text` use the active encoding.

### 4.4 Binary inclusion, reservations, and fill

#### `.incbin`

- `.incbin` includes the raw bytes of a binary file at the current program counter.
- Binary files are loaded only for active `.incbin` statements, including expanded
  macros or segments. An inactive conditional or an unused definition does not
  require its binary file to exist. Relative paths in a definition use that
  definition's source-file directory; bytes are reused across assembly passes.
- For a relative binary path, **opForge** searches the directory of the file that
  contains the `.incbin`, then the assembly root, then any additional
  `-I/--include-path` roots. The assembly root is the input folder (for example
  `src`) or the directory containing the root source file when you pass it directly.
- Absolute binary paths and parent-relative paths must resolve inside one of
  those allowed roots. See [textual include search](#71-textual-includes) for
  the corresponding `.include` rules.

#### `.ds`

`.ds expr` reserves the given number of bytes at the current program counter.

#### `.res`

`.res unit, count` reserves uninitialized storage in a `kind=bss` section.
The two-operand form is an error outside BSS. Add a literal zero as the
third operand to allow initialized storage too. For example, `.res word, 3, 0`
reserves three words in BSS and emits three zero words in CODE, DATA or
flat output. Other fallback values and expressions are invalid.
For `word`, the unit size follows the current CPU word size. See
[section kinds](#81-named-sections).

#### `.fill` (data)

`.fill unit, count, value` emits the value repeatedly in the selected unit.
For `word`, the unit size follows the current CPU word size. Values outside
the selected unit after low-32-bit scalar conversion are errors. The count
must be nonnegative; zero still evaluates the value and emits no bytes.
Not permitted in `kind=bss` sections. In sections selected for Hunk output,
the unit must be a named width such as `word` or a literal unit expression,
and the value expression must be literal. The count may be computed.

## 5. Assembly-time decisions

### 5.1 Conditional assembly and symbol presence

#### `.if`, `.elseif`, `.else`, `.endif`

```
.if expr
.elseif expr
.else
.endif
```

`.if` and `.elseif` test the full scalar value: zero is false and any nonzero
value is true, including values whose low 32 bits are zero. Conditional
expressions inside inactive parents, and `.elseif` expressions after an
earlier branch wins, are not evaluated. Syntax and branch structure remain
checked: `.else` or `.elseif` after `.else` is invalid even when its expression
would otherwise be skipped.

Parentheses group an expression and `!` inverts its truth value.
For example, `.if $ffffffff+1` selects its branch, as does `.if !(0)`.

```asm
    count := 2
    .if (count - 1)
        .byte 1
    .endif
    .if !(count - 2)
        .byte 2
    .endif
```

Both conditions are true, so the example emits `01 02`.

A label on `.if`, `.elseif`, `.else` or `.endif` names the current address
before that control is evaluated. Its visibility follows the enclosing branch:
an active parent publishes the label even when this control selects no body;
an inactive parent publishes none of its nested control labels. The ordinary
readonly ownership and scope rules apply. Both canonical colonless labels and
explicit-colon labels are accepted:

```asm
    .org $1000
opening .if opening == $
    .byte 1
closing: .endif
```

`opening` is set to `$1000` before the test, so `opening == $` is true.
The body emits one byte, `01`. The program counter advances to `$1001`,
which is the address assigned to `closing`.

#### Preprocessor definitions and symbol presence

##### `.declared(name)`

In an `.if` or `.elseif` expression, `.declared(name)` tests whether a
plain assembler name has already been declared in the current pass. It
returns 1 or 0. A label or a constant with value zero counts. Skipped
definitions and values left over from an earlier pass do not count.
The argument is a name, so a forward query does not read an undefined
value. Use a single unqualified name. Inside a statement, macro or segment
the query checks the caller’s module, even when the macro creates its own
local block. Use `.ifdef` for command-line and preprocessor definitions.

```asm
    .if !(.declared(Zero))
        .byte 1
    .endif
Zero = 0
    .if (.declared(Zero) + .declared(Missing)) == 1
        .byte 2
    .endif
```

Both conditions are true. This example emits `01 02` on every pass.

```asm
    .statement TEST ident:key
        .if .declared(.key)
            .byte 7
        .endif
    .endstatement
    TEST item
item = 0
    TEST item
```

Only the second invocation emits a byte. On both editions use this query
in `.if` and `.elseif` conditions. Other expression contexts are outside
the portable subset.

##### `.ifdef`, `.ifndef`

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
- Preprocessor directives run before macro expansion.
- Assembly `.if`/`.match` and repetition activity is owned by assembly traversal,
  not the preprocessor. The **PC edition** retains deferred includes for that traversal rather
  than opening them while preprocessing a dormant definition or branch.
- Repeat `-D/--define NAME[=VALUE]` to define preprocessor names. Names are
  case-insensitive, an omitted value is `1`, and the last definition wins.
  A zero or empty value still counts as defined in `.ifdef` and `.elseif`.
  Ordinary source expands whole names as text. Quoted text and comments keep
  their spelling. Includes and imported modules inherit the definitions.
- The **AmigaOS** CLI supports up to 4 KiB of definition arguments,
  including one terminator per argument, and 16 nested conditional frames.
  Replacements on **AmigaOS** expand within a single source line.

### 5.2 Match expressions

#### `.match`, `.endmatch`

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

The opening `.match` requires one numeric or string expression. The first
matching `.case` wins, and `.default` runs when no case matches. Numeric
values compare their low 32 bits. Strings compare their decoded bytes
case-sensitively. For numeric comparisons, a string that encodes to one or
two bytes in the active text encoding can match its packed numeric value.

Examples: `-1` matches `$ffffffff`, and `$ffffffff+1` matches `0`.

#### `.case`, `.default`

Each `.case` tests its values from left to right and stops at its first
match. Later cases are skipped. A `.case` after `.default` is an error.

A plain case body uses the surrounding scope. An explicit block gives its
declarations a local scope.

In the following example, `width` belongs to the `toolbar` block.

```asm
kind .const "Toolbar"

    .match kind
    .case "Toolbar"
toolbar .block
width .const 12
    .byte width
.bend
    .case "Status"
    .byte 4
    .endmatch
```

Labels on `.match`, `.case`, `.default` and `.endmatch` follow the enclosing
activity and current-address rules described above for `.if` controls. Both
colonless and explicit-colon labels are accepted; inactive parents publish no
nested control labels.

Forward immutable selectors and case values participate in guarded loop-layout
replay. The selected case or default arm owns its executed immutable declarations
and repetitions, so an initially provisional choice can resolve to another arm
before emission. Mutable values, labels and iterator-dependent predicates retain
the normal layout-instability checks; they do not certify a changed traversal.

### 5.3 Repetition and scoped loops

#### `.for`, `.endfor`

A regular `.for` repeats emissions without creating a block for each
iteration. This loop emits `00 01 02`:

```asm
    .for i in 0..=2
    .byte i
    .endfor
```

#### `.bfor`

A `.bfor` creates a fresh scope on each iteration. The same label or
local declaration can be used in each copy of the body. Here the loop
emits the same three bytes, but gives each byte its own `value` label:

```asm
    .cpu 6502
    .org $1000
items .bfor i in 0..=2
value .byte i
    .endfor
    .word items[1].value    ; emits $01, $10 (address $1001)
```

In this example, the three `value` labels are at `$1000`, `$1001` and
`$1002`. Naming the loop `items` lets later code select an iteration by
zero-based index: `items[1]` is the second iteration and `items[1].value`
is its label. There is no bare `value` label after the loop. The scopes
and the indexed names are assembly-time constructs; the extra two bytes
come from the explicit `.word`, which emits the address, not the byte
stored there.

#### Counted and iterable forms of `.for`

An unscoped `.for` accepts a count or an iterable:

```
.for 4
    .byte $ff
.endfor

.for n in {1, 3, 5}
    .byte n
.endfor
```

#### `.while`, `.bwhile`, `.endwhile`

```
.while expr
    ; body
.endwhile
```

`.while` repeats while its condition is true. `.bwhile … .endwhile` creates
a fresh scope for each iteration.

#### Rules for repetition

Notes:
- Active unscoped `.for`/`.while` bodies reject labels and declarations,
  including macro-local declarations produced by expansion. Inactive bodies
  and zero-iteration loops do not trigger this restriction; nested scoped
  loops retain their own declaration rules.
- Labels on `.endfor`/`.endwhile` are rejected.
- Loop iteration counts must be stable between the accepted sizing traversal and emission.
- An unavailable counted-loop value is provisional, not a known zero. Forward
  immutable counts can resolve during sizing; layout-dependent counts must still
  match the observed traversal on every target CPU.
- The **PC edition** defaults to a loop limit of 65,536 iterations. Change it with
  [`--max-loop-iterations`](#91-command-line-options) or
  `OPFORGE_MAX_LOOP_ITERATIONS`. **AmigaOS** uses a fixed limit of 65,536 and does
  not accept the PC flag.
- Inline iterable range/list expressions are evaluated as full signed assembler
  values, like named snapshots. Scalar iterator elements retain their signed
  64-bit values; the iteration-count limit is independent of element magnitude.
- In iterable `.for` syntax, `in` is a contextual marker and is not globally
  reserved as a name.
- An iterator may use a register spelling, such as `d0` on 68020 or `a` on 6502.
  It supplies the loop value in expressions; instruction register operands keep
  their register meaning. The input collection is evaluated before activating
  the iterator, and any shadowed value is restored after the loop.
- On **AmigaOS**, an active iterator shadows an imported bare name;
  qualified references still resolve to their declarations. Indexed list
  elements preserve record members and relocation identity; iterator bindings
  retain only the scalar value. An iterator that shadows a section label does
  not inherit its relocation.
- The **AmigaOS** assembler supports local labels and constants in scoped
  repetitions and member access through labeled occurrences. A loop or branch resolved
  during layout must stabilize before final emission. Active missing values,
  cyclic definitions, and references to names outside their scope are errors.
- On **AmigaOS**, includes inside loops require an iteration sequence known during
  source preparation. Layout-dependent branches also restrict operations
  that require preparation, such as file actions, configuration and macro
  definitions. For supported combinations and limits, see the
  [**AmigaOS** frontend boundary](plans/compact-frontend-vm-boundary.md).

### 5.4 Forward values and layout-dependent decisions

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
These are assembly-time rules and do not depend on the target CPU. Only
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

### 5.5 Guards, errors and warnings

#### `.guard`, `.endguard`

`.guard condition` processes its body only when the assembly-time condition
is false. It does not return from a macro or stop assembly on its own.
If the body completes normally, assembly continues after `.endguard`.

#### `.error`

`.error "message"` fails assembly when reached in active source. Use it
inside or outside a guard. The check runs at assembly time.

Example: the first guard rejects an invalid column count; the second
conditionally emits a layout marker.

```asm
    .cpu 6502
    .org 0
columns .const 40

    .guard columns > 0 && columns <= 255
        .error "columns must be in 1..255"
    .endguard

    .guard columns >= 80
        .byte $01  ; Include a marker for a compact layout.
    .endguard
    .byte columns
```

- With `columns = 40`, the first guard skips the error, and the second emits
  the marker. Assembly continues after it, so the output is `01 28`.
- With `columns = 80`, both bodies are skipped and the output is `50`.
- With `columns = 0`, assembly fails with `columns must be in 1..255`.

#### `.warning`

On PC and AmigaOS, `.warning "message"` reports a warning and continues
assembly without emitting bytes. It takes one quoted string, just like
[`.error`](#error). A missing or malformed message is an assembly error.

Use it directly in source or inside a `.statement`, `.macro` or `.segment`.
Only active expansions on the final pass report warnings. Unused definitions
and skipped branches stay silent. The diagnostic points to the quoted
message in the template definition.

Both editions support `--Werror` to return a failure status after writing
output. On PC, use `--no-warn` to suppress warnings. See [diagnostic options](#94-diagnostics-and-exit-status).

In this example, `PACK` warns when a row exceeds two bytes. The first
call supplies three bytes and warns once. The second supplies one byte
and stays silent. The output is `48 69 00 07`.

```asm
    .cpu 6502
.statement PACK List<byte>:values
    .guard .len({.values}) <= 2
        .warning "long row"
    .endguard
    .byte .values
.endstatement
    PACK "Hi",0
    PACK 7
```

#### Optional captures with `.guardlet`

`.guardlet name = .capture` tests whether a macro capture is set. If it is
unset, the guard runs its body. If it is present, the guard skips its body
and binds `.name` for use after `.endguard`.
See [`.iflet`](#iflet) for the corresponding branch-on-presence form.

Example: the macro binds and replays the last statement of a nonempty body.

```asm
    .cpu 6502
    .org 0
EmitLast .macro List<Instruction> body
    .var last
    .for line in .body
        .assign last = .line
    .endfor
    .guardlet selected = .last
        .error "EmitLast needs at least one line"
    .endguard
    .splice .selected
.endmacro
    .EmitLast .byte $2a
```

This emits `2A`: the loop sets `.last`, and `.splice .selected` inserts that
line. Pass an empty `.block`/`.bend` instead and assembly fails with
`EmitLast needs at least one line`. The empty list is present, but the loop
never runs, so `.last` stays unset. See [macro-local capture validation](#64-macro-local-bindings-and-capture-validation)
for an example that selects a particular statement.

## 6. Extending the language

### 6.1 Macros and segments

Macros and segments are named source templates. Both accept parameters and
expand at the call site during assembly, without a runtime call. A `.macro`
expands in a new scope; a `.segment` expands in the caller's current scope.
See [scope and expansion rules](#66-scope-and-expansion-rules).

#### `.macro`, `.endmacro`, `.endm`

`EmitPair` declares a required parameter, `first`, and a second parameter
with a default, `second=2`. The body references them as `.first` and `.second`.

```asm
EmitPair .macro first, second=2
    .byte .first, .second
.endmacro

    .EmitPair 1
```

`.EmitPair 1` emits `01 02`; `.EmitPair 1, 7` emits `01 07`.
Call arguments may also be parenthesized: `.EmitPair(1)`.

Equivalent directive-first definition (`.endm` is an alias for `.endmacro`):

```asm
.macro EmitPair(first, second=2)
    .byte .first, .second
.endm
```

#### `.segment`, `.endsegment`, `.ends`

A segment introduces no implicit block scope. Names declared by its body
belong to the caller's scope.

Example: `.MarkByte 7` defines `marker` at the address of the emitted byte.

```asm
    .cpu 6502
    .org $1000

MarkByte .segment value
marker
    .byte .value
.endsegment

    .MarkByte 7
    .word marker
```

The output is `07 00 10`: the byte `07` followed by the little-endian word
`$1000`. A second call in the same scope attempts to redefine `marker`.
Segments do not control output placement; see [named sections](#81-named-sections).

Equivalent directive-first definition (`.ends` is an alias for `.endsegment`):

```asm
.segment MarkByte(value)
marker
    .byte .value
.ends
```

### 6.2 Parameters, substitution, and name lookup

#### Parameter references in the body

A `.macro` or `.segment` signature declares its parameters and any default
values. The body refers to those parameters through substitution:

- `.1` through `.9`: positional parameter references.
- `.name` or `.{name}`: named parameter references.
- `.@`: full argument list. For calls with named arguments, the list follows
  parameter declaration order and includes defaulted values.
- `@1` through `@9`: positional text substitution.

A parameter named `block` is valid in an instruction operand such as
` lea .block,a0`. In an inactive macro branch, operands named `macro`,
`endmacro`, `segment` or `endsegment` do not open or close acquisition
scopes on **AmigaOS**. This does not establish support for active template-marker operands;
the PC preprocessor rejects active ` lea .macro,a0` as a nested
definition.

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

#### Invocation-local identifiers

On Desktop and AmigaOS, `.unique()` inserts an identifier fragment in a `.statement`,
`.macro` or `.segment` body. Every occurrence in one invocation uses the
same fragment. Each nested or subsequent invocation gets its own fragment.

```asm
.statement Pair byte:value
.unique()first = .value
    .byte .checked(.unique()first, .unique()first+1)
.endstatement
    Pair 10
    Pair 20
```

This emits `0a 0b 14 15`. You can also use `tail.unique()` or `.unique()`
alone. Quoted strings and comments keep the literal spelling. Substituted
arguments are not rescanned for markers. Generated names belong to the
calling module and may appear in label listings. Avoid the reserved
`__opforge_unique_` prefix and never rely on the numbering across edits.
The editor declines to inline expansions containing generated identifiers.
The marker gives a name to an invocation. It does not create a scope or
relax loop restrictions on declarations. Use `.bfor` for scoped repetition.

#### Arguments at the call site

A macro or segment call binds its arguments to the parameters declared in
the definition. Arguments may be positional, named (`name=value`), or
positional followed by named. Argument names are case-insensitive; named
arguments may appear in any order. Each parameter can be supplied once.
Omitted parameters with defaults take their declared values. Use `==` for
equality in an argument expression. See [structured bodies](#63-structured-macro-bodies)
for `List<Instruction>` capture.

```
EMIT .macro value, count=1, marker=0
    .byte .value, .count, .marker
.endmacro

.EMIT 42, marker=7
.EMIT(marker=7, value=42)
```

Both calls bind `value=42`, `count=1`, and `marker=7`, and emit the bytes
`2A 01 07`.

#### Typed list parameters

Use one final `List<T>` parameter to accept a variable number of items.
Write the type without spaces and omit the default. In a macro or segment,
separate the type and parameter name with a space. In a statement signature
use a colon. Type names are case-insensitive.

| Parameter type | Contents | Availability |
|---|---|---|
| `List<byte>` | Bytes and quoted strings | PC and AmigaOS |
| `List<word>` | Unsigned 16-bit literals | PC and AmigaOS |
| `List<long>` | Unsigned 32-bit literals | PC and AmigaOS |
| `List<expr>` | Unevaluated expressions | PC and AmigaOS |
| `List<ident>` | Identifier spellings in source order | PC and AmigaOS |
| `List<Instruction>` | Captured statements | PC and AmigaOS |

`List<Instruction>` is available only in macros and segments. A data
parameter consumes the remaining comma-separated arguments. Put a
named list argument last. An empty item, a missing list or a list that
contributes no elements is an error. For numeric types, compatible list
literals in braces concatenate in order. Only `List<byte>` converts strings.
It takes the decoded bytes without adding a terminator. Use `List<expr>`
for symbols, arithmetic or strings that should remain individual expressions.

```asm
.statement PACK byte:tag "," List<byte>:values
    .byte .tag, .len({.values}), .values
.endstatement
.macro Send(tag, List<byte> data)
    PACK .tag, .data
.endmacro
Count .segment List<expr> items
    .byte .len({.items}), .items
.endsegment

    .Send tag=9, data="text", $a0, 0
    .Count "text", $a0, 0
    .Send 8, {1,2}, {"A,;",{3,4}}, 5
```

The first call emits `09 06 74 65 78 74 A0 00`. The string contributes four
bytes to the count of six. The second emits `03 74 65 78 74 A0 00` because
it counts three expressions. The third emits `08 08 01 02 41 2C 3B 03 04 05`.
The comma and semicolon inside the string are data.

On AmigaOS, all arguments in a call share 192 bytes of packed tokens and
192 bytes of spelling. The expanded list must fit both limits. For example,
32 single-byte values use 160 bytes for the numbers and 31 for the commas.
A prefix argument leaves less room. Split longer tables across calls.

A data list occupies one parameter slot. Use `.values` to substitute the
comma-separated items into a directive or another call. Wrap the substitution
in braces to form a list expression for `.len({.values})`, `{.values}[0]`
or `.for item in {.values}`. A captured instruction list already represents
a structured value. Use `.len(.children)` and `.splice .children` directly.

#### Iterating over names

Use `List<ident>` for a nonempty comma-separated list of names. The
template keeps the spelling and case of each name, even if a symbol of
that name already has a value. A number, quoted string, missing item or
expression such as `item+1` is an error.

This example emits `09 0a 02 0a 01` on both editions. Each call gets its
own start label. The loop substitutes each name before `.byte` evaluates it.

```asm
.statement Row List<ident>:names
.unique()start:
    .for item in .names
        .byte .checked(.item)
    .endfor
    .byte .checked($-.unique()start)
.endstatement
Alpha .const 9
Beta  .const 10
    Row Alpha,Beta
    Row Beta
```

On Desktop, the same iteration can publish symbols in a Hunk object.

```asm
.statement Publish List<ident>:names
    .for name in .names
        .export .name
    .endfor
.endstatement
    Publish _First,_Second
_First:  .byte 1
_Second: .byte 2
.output "names.o",format=hunk-object
```

The direct `.for name in .names` form substitutes `.name` into the body
once per spelling during expansion. Use a fresh loop variable. Braces
would form an expression list and ask the assembler to evaluate the
names instead. Each receiving directive applies its usual checks. The
same rule applies to `List<ident> names` in a macro or segment.
A template can iterate over its names more than once. A numeric loop may
appear inside the body. Nested identifier loops are unsupported. To obtain
a different `.unique()` name per item, call another template in the loop.

### 6.3 Structured macro bodies

An ordinary macro body is the source in the definition that expands when
the macro is called. A **structured body** is separate source passed at the
call site as a `List<Instruction>` argument. It is captured as an ordered list
of statement nodes, not immediately expanded or emitted. The macro can
inspect or iterate the list and use `.splice` to replay captured statements.

#### Capture a body

Declare the capture as a final parameter, for example
`List<Instruction> children`, without a default. It takes the rest of the
call, after any scalar arguments. One inline instruction forms a
one-element list and keeps its operand commas. A named argument such as
`children=.block`, closed by `.bend`, captures zero or more statements.
The list can contain CPU instructions, directives, labels, and macro calls.
Blank and comment-only lines do not count as elements.

```asm
.cpu 68000
.org 0
EMIT .macro List<Instruction> children
    .let pending = .children
    .word .len(.pending)
    .for child in .pending
        .match .child.text
        .case "move.l d0,d1"
            .splice .child
        .endmatch
    .endfor
.endmacro

    .EMIT move.l d0,d1
    .EMIT children=.block
        nop
        move.l d0,d1  ; the trailing comment is not part of .text
    .bend
    .EMIT children=.block
    .bend
```

`.word .len(.pending)` emits the number of captured statements as a 16-bit
count. This example targets the 68000, so the count is big-endian: the
most significant byte comes first (`00 01` for a count of one). The macro
then replays only statements whose text matches `move.l d0,d1`. Its 68000
opcode is `$2200`, encoded as `22 00`.

- Inline call: `00 01` (count of one), then `22 00` (opcode).
- Block call: `00 02` (count of two), then `22 00` (opcode). The `nop`
  is counted but not replayed; the comment does not affect the match.
- Empty block: `00 00` (count of zero), with no opcode.

#### Inspect captured source

`.let name = .value` gives a captured list or node a local name and emits
no source. References like `.pending` are case-insensitive. A binding is
visible from its declaration to the end of the macro expansion, structured
loop iteration, or conditional branch that contains it. A binding may refer
to another binding and cannot reuse a parameter name or a name already bound
in the same scope.

In the example, `.len(.pending)` counts the elements in the list. The loop
can inspect each node through `.child.mnemonic` or `.child.text`. The `.text` property returns the first
captured line with surrounding whitespace and the trailing comment removed.
It preserves the spelling inside the line, including quoted semicolons. A
nested macro invocation occupies one node. Inspection does not expand or
assemble the captured source.

#### Replay captured source with `.splice`

`.splice .child` replays a captured statement; `.splice .pending` replays a
captured list in source order. The source is assembled at the splice position
in the original caller's scope, not the macro's local scope.

In the `EMIT` example above, `.word .len(.pending)` emits the count and
`.splice .child` emits the matching instruction. Without the splice, each
call would emit only its count word.

### 6.4 Macro-local bindings and capture validation

#### `.let`

`.let name = .capture` declares an immutable macro-local binding. It
requires a captured list or node as its initializer.

#### `.var` (macro local)

`.var name` declares a mutable macro-local binding that starts unset.
`.var name = .capture` initializes it with a captured list or node.

#### `.assign`

`.assign name = .capture` updates the nearest declared mutable macro local
when executed, including inside an active branch or loop. Assignment to an
immutable `.let` binding is an assembly error. Each expansion starts with
fresh locals.

The [label-first assembler form](#33-constants-variables-and-assignments)
`.var` declares ordinary mutable symbols rather than macro-local captures.

#### `.iflet`

`.iflet name = .capture` binds the capture and selects its branch when the
capture is present. The binding is available in that branch until `.else`
or `.endif`. The related [`.guardlet` form](#optional-captures-with-guardlet)
selects its branch when the capture is unset and binds a present capture
after `.endguard`. A [splice](#replay-captured-source-with-splice) of either
binding replays the original capture in caller scope.

#### Capture validation example

```asm
.cpu 68000
.org 0
Toolbar .macro value
    .byte .value
.endmacro

Pane .macro List<Instruction> children
    .var toolbar
    .for child in .children
        .match .child.mnemonic
        .case "Toolbar"
            .assign toolbar = .child
        .endmatch
    .endfor
    .guardlet primary = .toolbar
        .error "Pane requires a Toolbar"
    .endguard
    .splice .primary
.endmacro

    .Pane children=.block
        .byte $ff
        .Toolbar 7
    .bend
```

This emits only `07`. The unspliced `.byte $ff` does not emit. Removing
the `.Toolbar 7` call produces the authored error.

A capture known during macro expansion can also feed a structured `.for` or
node inspection. Captures selected during assembly can be assigned, tested
for presence, or spliced.

#### Capture presence and length

A captured empty list is present and has length zero. Presence tests do not
distinguish an empty list from a nonempty one. A [length condition](#len) in
[`.guard`](#guard-endguard) can distinguish them.

```asm
    .cpu 6502
    .org 0
EmitNonempty .macro List<Instruction> body
    .guard .len(.body) > 0
        .error "EmitNonempty requires a nonempty body"
    .endguard
    .splice .body
.endmacro
    .EmitNonempty .byte 7
```

Example: the guard rejects an empty body before the macro can splice it.
The shown call emits `07`. An empty `.block`/`.bend` produces the quoted
assembly error instead.

#### `.isset`

`.isset(name)` tests whether a macro-local capture is set. It can supply
the condition of a [`.guard`](#guard-endguard). The name is written without
a leading dot.

#### Layout-dependent captures and host limits

When a macro generates a `.block`/`.bend` argument, substitution uses that
macro’s parameters; expansion of the generating macro resumes after the
matching `.bend`. On **AmigaOS**, assignment to a `.let` is an error even in
an inactive branch with a known condition.

Capture assignment can depend on a branch resolved during layout. An
optional binding snapshots the selected capture. A list selected during
layout supports length queries; a structured loop snapshots that list on
entry and visits nodes in source order. Node inspection and replay follow
the [structured-body rules](#63-structured-macro-bodies), including deferral
until an explicit splice and preservation of caller scope.

A local that holds a selected node exposes its captured text directly.
An immutable alias retains that text even if the original mutable local is
assigned again. On **AmigaOS**, the text can span multiple prepared records
and follows the assembler’s 4096-byte source-line limit. The default PC
tokenizer allows 4096 lexeme bytes per line, including strings emitted from
captured text. The retro profile and packages with lower budgets apply their
own limits.

For example, if a layout condition selects a node into `.selected`,
`.selected.text` reads it directly. The alias `.let saved = .selected`
retains the selection across subsequent assignments to `selected`.

The [PC ANSI example](../examples/structured_ui/README.md) builds a retained
object tree with nested macros and a button handler binding.

### 6.5 Statement patterns and typed operands

#### `.statement`, `.endstatement`

`.statement` can be used to add instructions or operand forms that **opForge**
does not provide for the selected CPU, using ordinary assembler notation. This
is particularly useful for retrocomputing projects developing FPGA-based CPU
extensions, where new instructions can be defined in assembly source before
built-in support is available. The signature defines a mnemonic and operand
pattern. A call uses the bare mnemonic, without a leading dot, and matching
operands; the statement body expands at the call site.

For example, this definition encodes the 68000 data-register form of
`move.b`. Each lowercase `d` must be adjacent to its captured register
number. The assembler already supports `move.b`; this definition shows
how a statement can emit the same instruction word directly.

```asm
.cpu 68000
.org 0

.statement move.b "d"[{byte:src}] "," "d"[{byte:dst}]
    .guard .src >= 0 && .src <= 7 && .dst >= 0 && .dst <= 7
        .error "MOVE.B example requires D0 through D7"
    .endguard
    .word $1000 | (.dst << 9) | .src
.endstatement

; Other MOVE.B sources: address indirect (plain, postincrement,
; predecrement, displacement, indexed), absolute (short or long),
; PC-relative (displacement or indexed), and immediate.
; Other MOVE.B destinations: address indirect and absolute.
; MOVE.W, MOVE.L, MOVEA.W, and MOVEA.L are not defined here.

    move.b d0, d2               ; emits $1400 as bytes 14 00
```

The definition puts the destination register in bits 11–9 and the
source register in bits 2–0 of the instruction word.

Rules:
- Typed captures use the explicit `type:name` form (e.g. `byte:val`, `char:reg`).
- Literal commas must be quoted as `","` inside signatures.
- `"code"` requires the exact spelling. Use `i"code"` to ignore ASCII letter
  case in this literal only. Keep the `i` adjacent to the quote. Both forms
  have equal specificity. If both win, the call is ambiguous.
- Statement labels may include dots (e.g. `move.b`, `move.l`).
- Boundary spans `[{ ... }]` enforce adjacency rules within the span.

Capture types (built-in):
- `byte`, `word`, `long`, `char`, `str`, `ident`
- `ident:name` captures one identifier or register token with its spelling
  intact. It rejects numbers, quoted strings and compound expressions.
  For example, `.statement PublishOne ident:name` can use `.export .name`
  in its body. The receiving directive still validates the name and binding.
  For several names use [`List<ident>`](#iterating-over-names) on either edition.
- `byte` matches a single token that is either a numeric literal in `-128..=255`, an
  identifier/register, or a 1-byte quoted string.
- `word` matches a single token that is either a numeric literal in `-32768..=65535`, an
  identifier/register, or a 1-2 byte quoted string.
- `long` matches a single token that is either a numeric literal in
  `-2147483648..=4294967295` or an identifier/register. Quoted strings do not match
  `long`.
- Numeric captures match single tokens. For expressions such as `label+4` or
  `1<<24`, use a final `expr:value`. It accepts a scalar expression and
  substitutes its source text. A single byte such as `'A'` counts as a
  character value. A standalone multi-byte string is invalid. Parenthesize `(.value)` in a larger expression.
  Separate preceding scalar operands with literal commas as for a data list.
- A leading `label:name` requires an explicit invocation label and consumes
  it without binding the current address. No comma separates it from the
  first operand. A keyword using `label` or `expr` must have one definition.

```asm
    .statement BIND label:key expr:value
        .key = .value
    .endstatement
first BIND 2 + 3 * 4
    second: BIND (first - 2)
    .byte first,second          ; 14, 12
```

On PC and AmigaOS, a [typed data list](#typed-list-parameters) can occupy the last
capture, as in `.statement Words List<word>:values`. Prefix parameters must
be scalar captures separated by literal `","` atoms, including the comma
before the list. Use a distinct keyword for a list statement. The prototype
rejects calls with competing overloads. List statements require a complete
keyword and support no adjacency boundaries.

Reference example: [examples/statement_expansion.asm](../examples/opcore/statement_expansion.asm)

Expansion model:
- `.statement` definitions are expanded by the macro processor **before parsing**.
- Each module has a flat statement keyword registry. Blocks and namespaces do
  not create nearer statement overload scopes. `.use` controls exposed keys,
  including selected names, aliases and full module qualification.

### 6.6 Scope and expansion rules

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

## 7. Organizing a project

### 7.1 Textual includes

#### `.include`

```
.include "file"
```

Notes:
- An active `.include` supplies source to the current module. It can also
  introduce a complete [sibling module (§7.2)](#72-modules-and-root-input) or
  a [module-scope `.use` directive (§7.3)](#73-importing-modules-with-use).
- Includes inside assembly conditionals, repetitions,
  macros, segments and statements run only when reached on an active path. Unused
  definitions and zero-iteration loops do not require their included files to
  exist. Constants and definitions from the included file are available to
  subsequent lines. In a macro, segment, or statement body, **opForge** substitutes
  any parameters or captures in the filename before looking up the file.
  By default a relative filename starts in the directory containing the
  definition. Use [`.callerpath()`](#callerpath) to select the invocation instead.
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
- Counted loops and loops over scalar lists or ranges can read files directly
  or through expanded definitions, including nested macro calls. Scoped loops
  preserve iteration-local names; named scoped loops also retain the iteration
  collection. A forward count in a loop that does not read files follows
  the [ordinary layout rules](#54-forward-values-and-layout-dependent-decisions).
- In flat code, `.if` and `.elseif` can select an `.include` or `.incbin` using
  the current program counter and finalized values from earlier statements.
  A `.match` selector and evaluated `.case` operands can read the same values.
  The first matching `.case` or `.default` can read an included file directly
  or through an already-defined macro. Unselected arms do not open files.

  Example: after `start: .byte $11`, `.if $-start == 1` selects its body.
- A file-reading `.while` guard can use `$`, the previous ordinary statement's
  start address, or a finalized label. In a standalone placed concrete section,
  a guard such as `$-start < 2` cancels the section base when `start` is a
  finalized label in the same section. Sizing and emission must agree on which
  iterations execute.
- Included module declarations, sections, and `.use` directives participate in
  module discovery and dependency ordering. Nested includes and binary assets
  retain their source-file origins. A selected file is processed in full:
  an active missing include in a sibling module is an error, but an unselected
  module file is not opened for its includes.
- Includes search the including file’s directory first, then the entry file’s
  directory, then explicit `-I/--include-path` roots.
- Absolute include paths and parent-relative traversals are accepted only when they
  resolve inside those allowed roots.

**AmigaOS** limits:

- If an `.include` appears later in the same `.match`, all operands of the
  winning `.case` must be available, even when that include is in an
  unselected arm. The **PC edition** stops evaluating case operands at the
  first match.

  Example: with selector `1` and a later `.include`, the **PC edition** accepts
  `.case 1, missing` without resolving `missing`; **AmigaOS** rejects it.
- Both editions reject changes in loop traversal between passes. **AmigaOS**
  also checks placement before opening the included file. To use placed
  addresses for file selection in a standalone concrete section, the matching
  `.endsection` and `.place` must be unconditional in the root source. The
  guard must make the same decision at section-relative offsets and at placed
  addresses. It can read finalized labels from the same section or constants
  that retain a label address or the difference between two such addresses.
- Before a file-reading guard, a literal `.align` can advance sizing when the
  section origin is a multiple of the alignment boundary. Operand-free
  instructions and supported direct or immediate scalar operands (with an
  optional register) can advance sizing when the active CPU's encoder can
  prove the instruction width without relying on placement.

Use [`.incbin`](#44-binary-inclusion-reservations-and-fill) for binary assets and [`.use`](#72-modules-and-root-input) for module dependencies.

#### `.callerpath()`

On PC and AmigaOS, a `.statement`, `.macro` or `.segment` can use
`.include .callerpath("file")` to read a file relative to the source line
that invoked it. Only this include changes its starting directory.

```asm
.statement LOAD str:path
    .include .callerpath(".path")
.endstatement

Fetch .macro file
    .include .callerpath(.file)
.endmacro

    LOAD "parts/a.i"
    .Fetch "parts/b.i"
```

A `str` capture substitutes the contents of the string, so the statement
supplies the quotes. Ordinary macro and segment arguments retain the quotes
from the call. After substitution the wrapper accepts exactly one nonempty
quoted relative filename. Use the wrapper as the operand of a template's
`.include` or `.incbin` on either edition, for example
`.incbin .callerpath("tiles.bin")`. This reads the binary beside the call
without searching include directories. Ordinary `.incbin` in a template
still starts beside the definition.

For example, if `lib/helpers.i` defines both templates and `gfx/draw.s`
calls them, the examples read `gfx/parts/a.i` and `gfx/parts/b.i`. A plain
`.include "parts/a.i"` in either body starts in `lib/`. If one template
invokes another, the inner template uses the file containing that immediate
call. The wrapper never falls back to include search paths. Normal access
and cycle checks still apply. Each child file resolves its own includes.

### 7.2 Modules and root input

#### `.module`, `.endmodule`

`.module ID` opens a named unit of assembly with its own symbol scope
and public interface. `.endmodule` closes it. [`.include`](#include)
takes a filename and normally inserts its source into the current module.
[`.use`](#use) takes a module ID and imports public names without merging
the dependency’s scope into the importer. At an active `.use` site,
**opForge** resolves the ID to its module definition, looking in the
project’s module search roots if needed. An explicit module ID need not
match its filename or directory layout.

#### `.pub`, `.priv`

`.pub` marks subsequent definitions public; `.priv` marks subsequent
definitions private. This applies to labels, constants, variables, macros,
segments, and statements. Only public definitions form the interface
available to [`.use`](#use). An import qualifier does not expose a
private definition.

A literal call in the body of an imported `.macro`, `.segment` or
`.statement` can use a private template from its defining module.
This lookup takes precedence over a same-named template in the caller.
It also applies to nested private calls. The helper keeps its normal
execution scope. A `.segment` can update caller variables and a `.macro`
still opens a local block.

```asm
.module parts
    .priv
EmitByte .macro value
    .byte .value
.endmacro
    .pub
Outer .macro
    .EmitByte $34
.endmacro
.endmodule

.module main
    .use parts (Outer as chosen)
EmitByte .macro
    .byte $ff
.endmacro
    .chosen
    .EmitByte
.endmodule
```

This emits `$34, $ff`. Only `Outer` is imported. Removing the caller's
`EmitByte` makes the last call an error.

#### Module lookup

The entry file selected by the [CLI input option](#91-command-line-options)
sets the first module search root. `-M` (`--module-path`) adds directories
for `.use` to search, including for transitive imports. `-I`
(`--include-path`) is separate: it adds roots for filename-based includes,
not module IDs. See [module search and dependency order](#module-search-and-dependency-order)
for the full lookup rules.

Example: `.use util.math` in `src/main.asm` resolves to the definition in
`library/arithmetic.asm` when `library` is a module search root.

`src/main.asm`:

```asm
    .module app.main
    .cpu 6502
    .use util.math
    .byte math.sample
    .endmodule
```

`library/arithmetic.asm`:

```asm
    .module util.math
    .pub
sample .const $2A
    .endmodule
```

`opforge -i src -M library --bin demo.bin` emits `2A`.

#### Entry file and root module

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

### 7.3 Importing modules with `.use`

#### `.use`

`.use` declares a dependency **at module scope**. Only
[public definitions](#pub-priv) can be imported. The module ID is
required. Optional clauses follow in this order: a selection in
parentheses, a module qualifier with `as`, configuration with `with`,
then section mapping with `map`.

##### Import with the default qualifier

`.use util.math` makes public names available under `math`, the last
component of the module ID. For example, `math.add16` addresses the
exported name without importing `add16` as a bare name.

##### Set an explicit qualifier with `as`

`.use util.math as M` binds `M` instead of the default qualifier. Refer
to the export as `M.add16`. The ID used to locate the module remains
`util.math`.

##### Select names to import directly

`.use util.math (add16, sub16 as sub)` imports the selected public names
directly into the current module scope. The imported bare names are
`add16` and `sub`, not `sub16`. Public macros, segments, and
statements can also be selected. Macro and segment defaults stay with
their definitions.

##### Import all public names with `(*)`

`.use util.math (*)` makes all public names directly available without a
qualifier. The wildcard is the only item in the selection and cannot be
combined with a module qualifier.

##### Keep a selection qualified

`.use util.math (add16) as M` makes the selected name available as
`M.add16`, without importing bare `add16`. A qualified selection
does not allow per-item aliases.

##### Supply configuration with `with`

`with (NAME=expression, ...)` evaluates values at the import site and
makes them private constants in the dependency. The selection and
qualifier still control how its public names are imported.
See [configuration values](#configuration-values) for evaluation rules
and edition limits.

Separate examples, with scalar and collection values:

```asm
    .use util.math with (FEATURE=1, COUNT=2)
    .use util.math with (INPUTS={2,4,6}, WINDOW=3..=9:3)
```

In the scalar example, the file defining `util.math` uses `FEATURE`
to control emission:

```asm
    .module util.math
    .if FEATURE
        .byte COUNT
    .endif
    .endmodule
```

With `FEATURE=1, COUNT=2` the module emits `02`. With `FEATURE=0`
and the same `COUNT` it emits no byte.

##### Map logical sections with `map`

A `map { logical -> concrete }` clause maps the dependency’s logical
section to a concrete section in the importing/root module. The import
must have a module qualifier. In the first example, `.use util.math`
already supplies the default qualifier `math`.

A selection such as `.use util.math (add16)` instead imports the bare
name `add16`, without a module qualifier. To attach a section map to
that selection, give the module a qualifier with `as M`, as in the
second example. The selected name is then `M.add16`.

```asm
    .use util.math map { code -> app_code }
    .use util.math (add16) as M map { code -> app_code }
```

Both forms map the logical section `code` to `app_code`. See
[regions and placement](#82-regions-placement-and-section-maps).

##### Qualifier lookup and block retention

A matching first-component qualifier takes precedence over full
module-ID matching. For example, after `.use catalog.deep as d`,
`d.SAVED.value` accesses the member of the exported instance `SAVED`.
A same-named local scope does not replace `d`, including for forward
member references and constant snapshots. A missing or private imported
target does not fall back to a local value. Without a matching qualifier,
multiple matching module IDs are ambiguous; there is no longest-prefix
rule.

Importing a name does not by itself make its `.block` live. A reference
from retained code or data to the imported block or a label within it
makes it live.

Imported public macros can be called through the qualifier directly in
source or from another macro body. A call in an inactive branch or an
unexpanded macro body does not force the definition to load. See
[qualified names](#qualified-names) for the syntax shared with other
qualified references.

### 7.4 Module configuration and resolution order

#### Configuration values

`with (NAME=expression, ...)` evaluates each value in the importing module at
the `.use` site. Numeric literals, earlier module-scope values and incoming
parameters are available; forward or assembly-time values are errors. Mutable
values include preceding compound updates such as `+=` and are snapshotted
at that site, so later replacements do not alter the imported value. Each
parameter becomes a private constant in the imported module. Repeated imports of one
module must agree on their complete values.

The **PC edition** supports numeric scalars, strings, flat lists, ranges,
struct types and struct instances. A `with` expression cannot contain a
string literal. Define a string-valued constant first, for example
`CONFIG_MODE .const "fast"`, and pass it with
`.use dep with (MODE=CONFIG_MODE)`. Writing `MODE="fast"` directly
in `with` is rejected. Struct parameters
preserve the declaring module's nominal type identity and field geometry;
an incoming type or its alias can construct instances in the dependency.
A schema must have known field sizes and conditional choices when passed.
Schemas and value declarations inside runtime loop bodies are unavailable
during preparation; values potentially changed by those bodies cannot supply
later parameters. Earlier read-only snapshots remain available.
Earlier instances and their members can also supply parameters. Preparation
carries captured values directly into assembly, so dependency ordering does
not require the caller's type declaration to have assembled first. Generated
parameter assignments are not printed as source lines.

**AmigaOS** accepts numeric scalars, strings, flat lists, and ranges as
configuration values. It accepts a quoted string literal directly in `with`.
Configuration expressions support `.len` and indexing, and values support
mutable snapshots and forwarding through imports. Struct configuration
requires the schema to be known during preparation.
Values potentially modified by a guard that cannot be evaluated during
preparation cannot supply configuration. Preparation-only declarations and
scope changes are restricted in branches retained for layout. **AmigaOS** numeric
literal packing has narrower limits than the **PC edition**.

#### Module search and dependency order

- Search roots: the **entry file directory**, followed by additional roots
  from [`-M` and the CLI configuration](#91-command-line-options). The
  same roots apply to transitive imports. Duplicate roots are scanned once.
- Each search root is scanned recursively for module source files.
- Both editions scan `.s`, `.i`, `.asm` and `.inc` for modules.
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

### 7.5 Root metadata and project defaults

#### `.meta`, `.endmeta`

Metadata belongs at the root module’s top level. `.meta` and `.endmeta`
enclose descriptive fields and output settings. Descriptive `.name`
does not set an output filename. The nested `.output` block sets a
file base name, requests listing, HEX, or BIN files, and supplies a
fill byte for binary output.

Close all metadata, output, and CPU blocks before the source pass ends.
Directives in inactive branches do not set or close metadata.

Example: the only initialized byte in this source is `2A` at `$1001`.

```asm
    .meta
        .name "Demo Project"
        .version "1.0.0"
        .output
            .name "demo"
            .list
            .hex "demo-hex"
            .bin "1000:1003"
            .fill "ff"
            .z80
                .name "demo-z80"
                .bin "1000:1001"
                .fill "00"
            .endz80
        .endoutput
    .endmeta

    .org $1001
    .byte $2a
```

Save it as `main.asm`. With the **PC edition**, the two commands select
different BIN ranges and fill bytes:

| Command | BIN file and bytes | Listing |
|---|---|---|
| `opforge --cpu z80 main.asm` | `demo-z80.bin`: `00 2A` | `demo-z80.lst` |
| `opforge --cpu 8085 main.asm` | `demo.bin`: `FF 2A FF FF` | `demo.lst` |

Both listings show `2A` at `$1001`. Both runs write the same
`demo-hex.hex`, which records the initialized byte without BIN fill:

```text
:011001002AC4
:00000001FF
```

#### Inline metadata shorthand

The inline forms set the same values without opening the corresponding
blocks. The allowed output keys in all of these forms are `name`, `list`,
`hex`, `bin`, and `fill`.

- **Outside `.meta`:** `.meta.name` and `.meta.version` set descriptive
  fields. `.meta.output.<key>` sets a default output entry;
  `.meta.output.<cpu>.<key>` sets a CPU-specific entry.
- **Directly inside `.meta`, outside its `.output` block:** omit
  the `.meta` prefix: `.output.<key>` or `.output.<cpu>.<key>`.
  For example, `.output.bin "1000:1003"` sets the default BIN range.
- **Inside the metadata `.output` block:** use the bare directives
  `.name`, `.list`, `.hex`, `.bin`, and `.fill`. Inside a CPU block
  the same directives set that target’s entries.

For example, these root-level lines are the inline equivalents of the
descriptive name, default output name, and Z80 output name above:

```asm
    .meta.name "Demo Project"
    .meta.output.name "demo"
    .meta.output.z80.name "demo-z80"
```

#### `.output`, `.endoutput` (metadata)

An operandless `.output` inside `.meta` starts the output settings
block, closed by `.endoutput`. The standalone
[`.output "file", format=...` artifact form](#output-artifact-specification)
takes a path and options in ordinary source. It declares a specific
artifact rather than setting a metadata default and does not have a
closing directive.

#### CPU-specific output settings

Inside a metadata `.output` block, `.<cpu>` and `.end<cpu>` enclose
entries for one target. For example, `.z80` and `.endz80` select the Z80
output settings; they do not change the assembly CPU. Use an identifier
spelling such as `m68020` for a block opener; an accepted numeric alias
can be used in a dotted form such as `.meta.output.68020.name`.
CPU spellings are case-insensitive and resolve to the same target IDs as
[`.cpu`](#cpu).

The selected CPU’s entries override the corresponding defaults.
Unspecified entries inherit their defaults. If a target specifies any
`.bin` entries, its full BIN list replaces the default BIN list rather
than appending to it. [CLI output options](#91-command-line-options)
can override the corresponding source settings.

#### CPU selection and separate binaries

`--cpu` selects the initial target. A source `.cpu` changes the active
target for following statements. CPU-specific metadata applies one set
of overrides to the assembly's output settings. It does not select
source, divide the emitted bytes by CPU, or run the assembler once per
CPU block. On the **PC edition**, metadata uses the target active at
the end of the first pass, which may differ from the initial target.

##### Separate builds with CPU-specific metadata

Assemble once per target, using separate entry files or
[conditional source selection](#ifdef-ifndef) in a shared entry. Keep
one target throughout each build when relying on its metadata defaults.
Use distinct output paths: an explicit name such as `demo-hex.hex`
above does not change just because the CPU does.

In this example, `BUILD_Z80` selects the source branch and its `.cpu`
directive. The `.meta` block names the output for the resulting target.

```asm
    .ifdef BUILD_Z80
        .cpu z80
        ld a,$2a
    .else
        .cpu 8085
        rim
    .endif

    .meta
        .output
            .name "i8085"
            .bin
            .z80
                .name "z80"
            .endz80
        .endoutput
    .endmeta
```

Save this source as `main.asm` and run each build separately:

- `opforge -D BUILD_Z80 -i main.asm` writes `z80.bin`: `3E 2A`.
- `opforge -i main.asm` writes `i8085.bin`: `20`.

The Z80 run inherits the default `.bin` request and overrides its base
name. The 8085 run uses both defaults.

##### Two binaries from one mixed-CPU assembly

Switch targets with `.cpu`, put each payload in its own placed section,
and select that section in its
[artifact output declaration](#output-artifact-specification).
**AmigaOS** needs matching
[CPU packages](#h5-how-cpu-support-packages-are-loaded) for both targets.

Example: one assembly writes both files.

```asm
    .region rom, $1000, $100f
    .cpu z80
    .section z80_code, kind=code
    ld a,$2a
    .endsection
    .cpu 8085
    .section i8085_code, kind=code
    rim
    .endsection
    .place z80_code in rom
    .place i8085_code in rom
    .output "z80.bin", format=bin, sections=z80_code
    .output "i8085.bin", format=bin, sections=i8085_code
```

`z80.bin` contains `3E 2A`; `i8085.bin` contains `20`. The output
declarations select the bytes by section, regardless of which target
is active at the end of the source.

For a fixed layout, set each binary's filename and memory range
separately. Both range endpoints are inclusive.

| Binary | Section | First address | Last address | Bytes |
|---|---|---|---|---|
| `z80.bin` | `z80_code` | `$1000` | `$1001` | `3E 2A` |
| `i8085.bin` | `i8085_code` | `$1002` | `$1002` | `20` |

Replace the example's two `.output` lines with these declarations:

```asm
    .output "z80.bin", format=bin, sections=z80_code, image="$1000..$1001", fill=$ff
    .output "i8085.bin", format=bin, sections=i8085_code, image="$1002..$1002", fill=$ff
```

The `image=` span fixes the output's address range; `fill=` supplies
bytes for any uninitialized addresses in it. Omit both options to let
the output follow the selected section. The
[metadata `.bin` form](#bin-metaoutputbin) can request the same ranges
but takes the filename and bounds together in one operand.

#### `.name`, `.meta.name`, `.meta.output.name`

Inside `.meta`, `.name` sets the metadata name. In a metadata `.output`
block, `.name` sets the output base name, as do
`.meta.output.name` and target-specific `.meta.output.<target>.name`.

#### `.version`, `.meta.version`

The metadata version is a string. It can be specified in the block or with
the inline form.

#### `.list`, `.meta.output.list`

Requests an assembly listing. An optional filename overrides the
default output base plus `.lst`. See [listing output](#84-flat-images-load-addresses-maps-and-listings)
for naming and format rules.

#### `.hex`, `.meta.output.hex`

Requests Intel HEX, optionally with a filename. With no filename the
request uses the output base plus `.hex`. Records are written at the
addresses of initialized bytes, including flat emission and placed sections.

#### `.bin`, `.meta.output.bin`

Requests raw binary output. The operand can be omitted for the emitted
span or supplied as a quoted filename, an inclusive hexadecimal range
such as `"1000:1003"`, or both as `"demo.bin:1000:1003"`.
Repeated `.bin` entries request multiple binaries. Ranges use placed
addresses and include flat emission and initialized bytes of placed
sections. Gaps use the configured fill byte.

To request the same two ranges in the mixed-CPU example through
metadata, replace the standalone artifact declarations with this block:

```asm
    .meta
        .output
            .bin "z80.bin:1000:1001"
            .bin "i8085.bin:1002:1002"
        .endoutput
    .endmeta
```

In each entry the filename, first address, and last address are parts
of one quoted operand, not separate options.

#### `.fill`, `.meta.output.fill` (metadata)

Sets the byte used to fill gaps in the metadata BIN range. Write it
as two hexadecimal digits, for example `"ff"`. This is separate
from the data-emitting `.fill` directive.

#### Output base name precedence

Output base precedence:

1. `-o/--outfile`
2. `.meta.output.<target>.name`
3. `.meta.output.name`
4. input base (file basename or folder name)

Examples in the repo:
- [examples/module_use_autoload.asm](../examples/opcore/module_use_autoload.asm)
- [examples/module_metadata_output.asm](../examples/opcore/module_metadata_output.asm)
- [examples/project_root/main.asm](../examples/opcore/project_root/main.asm)

## 8. Placing, linking, and writing output

### 8.1 Named sections

#### `.section`, `.endsection`

This is the part of the assembler that separates "where bytes are emitted"
from "where bytes finally land". In small sources the distinction can be
invisible, but once you have multiple output sections or Hunk memory classes it
becomes the main layout tool.

A typical flow looks like this:

```
.region ram, $1000, $10ff, align=16
.section data, kind=data, align=2, region=ram
.endsection
.section chipdata, kind=data, memory=chip
.endsection
.place data in ram
```

The main rules are:
- `.section` selects a named emission target; `.endsection` restores the previous target.
  Section names and `kind=` keywords are separate from expression values: a
  struct named `Data`, including one passed through typed `.use` configuration,
  does not prevent `.section data,kind=data`.
  Names are literal: `left.data` and `right.data` select distinct sections, and
  `data` differs from `main.data` even inside module `main`. Use the complete
  spelling in `.place`, import `map` clauses and output `sections=` lists;
  enclosing namespaces do not prefix section names. Both editions
  support these dotted names. Grammar keywords remain bare (`kind=data`, not
  `kind=left.data`).
- Only the selected conditional branch can open or close a section. A skipped
  `.section` does not declare a name or set its attributes. A skipped
  `.endsection` leaves the current emission target unchanged. This also applies
  inside a statement, macro or segment. Match each active opening with an
  active close on every path through the source.
- `.section` supports `kind=code|data|bss`, `align=<n>`, `region=<name>`, and
  `memory=any|chip|fast|slow`.

See [regions and placement](#82-regions-placement-and-section-maps) for where those sections land.

### 8.2 Regions, placement, and section maps

#### `.region`

A `.region` declaration uses the address range of the active CPU at that
line. A preceding `.cpu` switch can change which bounds are valid.

#### `.place`, `.pack`

Use `.place section in region` to place **one section**. Separate directives
let you choose a region and an optional `align=` for each section.

Use `.pack in region : section1, section2` to place **an ordered list** in one
region. It is equivalent to one `.place` per section in the order listed.
Both forms honor alignment, so `.pack` can still leave gaps.

Start with these sections. Note that `payload` is declared first:

```
.cpu 6502
.region rom, $1000, $10ff
.section payload, kind=data, align=4
    .byte $b1
.endsection
.section header, kind=data
    .byte $a1, $a2
.endsection
```

Append either these two directives:

```
.place header in rom
.place payload in rom
```

Or replace both with this one:

```
.pack in rom : header, payload
```

Either way, `header` starts at `$1000` and `payload` at `$1004`, leaving two
bytes between them. To start `payload` on an eight-byte boundary here, use
`.place payload in rom, align=8` in the first version; it lands at `$1008`.

- `.place` and `.pack` assign final section base addresses via regions.
  Placement reserves the completed section size, including later additions
  when the section is reopened or receives mapped module contents. Final
  placement uses the CPU active at the end of the pass. Sizing passes remeasure
  those contributions until placement stabilizes. A region that cannot hold the
  final extent is an error.
  **AmigaOS** `--bin` output from ordinary explicitly placed code/data sections follows
  address order even when declarations and `.place` directives use different
  orders. Gaps between regions use the configured fill byte.
- Sections referenced by non-Hunk `.output` directives must be explicitly placed.
- `memory=` is used by **AmigaOS** Hunk output. `chip` and `fast` set the Hunk
  allocation flags for the emitted segment; `any` is the default. `slow` is
  accepted as a source-level alias for unconstrained allocation because the
  executable Hunk format has explicit CHIP and FAST bits, but no separate SLOW
  bit.
- For **AmigaOS** Hunk output, `.region`, `.place`/`.pack`, and `sections=` are
  optional for a simple single-code-hunk source. If no explicit `.section` is
  defined and `.output ..., format=hunk` omits `sections=`, **opForge** treats the
  flat emitted program bytes as one implicit `code` section. The same implicit
  code-hunk shorthand is used when Hunk output is requested with CLI
  `--hunk [FILE]` and the source has no explicit `.section`.
- `.mapfile` and `.exportsections` may include unplaced sections.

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
section is code, it supplies the **AmigaOS** process entry. A named block at its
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

The **AmigaOS** assembler uses the same indexed geometry for placed sections, BSS,
mapped fragments and Hunk output. Placed flat sections support alignment, and
sizing replays discard provisional larger mapped extents before placing later
sections. **AmigaOS** flat output still requires the selected initialized payloads to
be contiguous in their stored order; Hunk output supports independent
serialization order. These focused layout checks do not establish complete
language parity between PC and **AmigaOS**; see the
[**AmigaOS** qualification status](plans/native-structural-evolution.md).

Each logical section maps to one concrete target per assembly. Distinct
logical sections cannot share a mapped target.

### 8.3 Output specifications

#### `.output` (artifact specification)

The standalone shorthand `.output "file", format=...` declares one
file artifact in ordinary source, outside `.meta`. It takes the path
and options on the directive and does not require `.endoutput`.
Unlike the [metadata `.output` block](#output-endoutput-metadata)
and its [inline forms](#inline-metadata-shorthand), this form selects
a container and can select sections or define an image span. The two
types of request can coexist in one assembly.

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
- `hunk` — **AmigaOS** executable Hunk format
- `hunk-object` — standalone Amiga linkable unit on both editions; see [object limits by edition](#standalone-hunk-objects)
- `hunklib` — indexed Amiga static link library
- `srec` — Motorola S-record

The format chooses the container; the options around it control how strictly
the placed sections must line up and what metadata is emitted alongside them.

Output mode rules:
- Default output mode is contiguous (`contiguous=true`): selected sections must be adjacent.
- Image output mode (`image=...` + `fill=...`) allows sparse placement within the
  configured span (wide addresses supported).
- PRG output prefixes a 2-byte little-endian load address (`loadaddr=` optional, must fit in 16 bits).
- Hunk output emits **AmigaOS** executable hunks. With explicit sections,
  `sections=` preserves the emitted Hunk segment order; without explicit
  sections, omitted `sections=` defaults to one code hunk from the flat source
  bytes. The shorthand also works in an implicit module; `.module` and
  `.endmodule` are not required just to declare the Hunk output. For no-frills
  CLI builds, `--cpu 68000 --hunk build/tool.hunk source.asm` can provide the
  target CPU and Hunk output path without requiring `.cpu` or `.output` in the
  source file. Hunk output also honors `.section ..., memory=chip|fast|slow|any`
  for selected sections.

The supported bare-symbol Hunk notation matrix is documented in
[the Hunk appendix](#g-amigaos-hunk-symbolic-operands-and-relocations).

`.output` supports integrated executable payloads for `bin`, `prg`, and
`hunk`. Both editions also support indexed Amiga static link libraries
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

### 8.4 Flat images, load addresses, maps, and listings

For a flat file, the selected sections supply placed bytes. A PRG adds
a two-byte load address; Intel HEX and S-records describe the address of
each data record. `-g` requests an execution-start record for HEX or
S-records, not for Hunk. `.mapfile` reports layout; `.exportsections`
writes sections separately.

#### `.mapfile`

- The **AmigaOS** CLI renders root `.output` and `.mapfile` requests from
  completed layout. Omit the map's `symbols` option or use `symbols=none` for
  region and section rows, including unplaced sections. Use `symbols=all`
  for every collected declaration or `symbols=public` for public declarations.
  Map rows preserve declaration spelling and reflect final values. Artifact
  paths follow AmigaDOS volume and directory syntax, such as
  `Work:build/layout.map`.
#### `.exportsections`

- Root `.exportsections dir="build/sections", format=bin` writes an individual
  `<section>.bin` file for each initialized section, including unplaced sections
  and sections omitted from a Hunk output. Add `include=bss` to write empty files
  for BSS sections. File names use the declared section spelling and follow the
  destination filesystem's naming rules.
#### Listing output

- On **AmigaOS**, root `.meta` block and inline forms are consumed before
  instruction selection. Supported `.hex` and `.bin` output settings use the
  final assembled image. Use `-l` or `--list [file]` to write a listing for a successful flat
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
  loops before that cutoff are not counted in the footer. **AmigaOS** listings do not include diagnostics.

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

### 8.5 Hunk executables and libraries

Hunk executables are relocated by the **AmigaOS** loader. See [the Hunk appendix](#g-amigaos-hunk-symbolic-operands-and-relocations) for symbolic operands and [output specifications](#83-output-specifications) for section selection.

#### Standalone Hunk objects

Both editions can generate a relocatable Amiga `HUNK_UNIT` from a flat source
with one implicit CODE section. For example:

```sh
opforge --cpu 68020 answer.s --hunk-object answer.o
```

Omit the `.output` line from the source example below when using the CLI flag.
The **PC edition** requires the output filename. On **AmigaOS**, the filename
may be omitted (`opforge --cpu 68020 answer.s --hunk-object`), in which case
the output uses the derived basename and `.o` extension. Place the input
before the flag when omitting the filename.

The object writer supports module-level `.export` of address labels, local 32-bit
relocations and resolved same-section branches. Use `.extern` for absolute
long references or 68k `jsr _Vector(a6)` calls. With `allow_absolute`, a
later absolute integer definition produces `EXT_ABS`. The 68k Motorola
profile supplies `XDEF` and `XREF` through the shared `compat.mot` statements.
Unresolved externals cannot choose a conditional branch. Compact guards
can still inspect the local address for alignment. See the
[native object limits and example](motorola-source-migration.md#standalone-code-objects-on-amigaos).

For explicit sections on AmigaOS, omit `--hunk-object` and use one
`.output "unit.o", format=hunk-object, sections=code,data,bss` with up to
32 concrete sections in output order. Only `format` and `sections` are
supported on this declaration. Close each dotted `.section` with `.endsection`.
Specify `memory=any`, `memory=chip` or `memory=fast` at most once per
`.section`. Use `.res byte,n` for BSS. See the [three-section example](motorola-source-migration.md#named-sections-on-amigaos).
Logical mappings and additional output declarations are unsupported on
this native object path.

On the **PC edition**, the explicit CLI output filename retains its extension.
Use only one of `--hunk` and `--hunk-object` on the command line. On the
**PC edition**, a separate source output can coexist at a different path.

```asm
.cpu 68000
.export _Answer
_Answer:
    moveq #42,d0
    rts
.output "answer.o", format=hunk-object
```

Declare one unqualified label per `.export` at module scope, before or
after its definition. The external name preserves the exact case and
leading underscore. The writer emits a section-relative `EXT_DEF` without
a module prefix. Duplicate exports, constants, missing labels and spelling
mismatches are errors. `.pub` still controls module visibility and archive
exports. It does not publish labels in a standalone object.

Flat sources get one implicit `CODE` section. On both editions, the
`sections=` list controls the order of explicit sections. Each exported
label must belong to at least one selected object section.
The writer supports up to four-byte alignment,
any, chip or fast memory, and big-endian absolute 32-bit relocations to
sections in the unit. It rejects `.linklib`, slow memory and debug options.
It does not write line tables.

Use `.extern name` at module scope to declare one external symbol. Keep
the exact linker spelling, including any leading underscore. Declare it
before use. A strict import cannot be defined locally. With `.extern`,
select only Hunk object outputs. A flat binary or executable cannot carry
an unresolved reference, even alongside an object output.

```asm
.cpu 68000
.extern _External
.export _Fetch
_Fetch:
    move.l #_External+4,d0
    rts
.output "fetch.o", format=hunk-object
```

An absolute 32-bit field such as `.long _External-4` or the immediate above
produces an `EXT_REF32` record. The field stores the addend.
`.long .checked(_External-4)` and the Motorola statement `DC.L _External-4`
produce the same field with [range checking](#checked-data-fields).
Undeclared names, unresolved conditions and arbitrary scalar
operations on imports are errors.

The 68000 family also supports `jsr _Vector(a6)` with a signed 16-bit
addend for absolute library vectors. The field uses `EXT_REF16` (131) as
verified with Apollo vasm and its linker. PC-relative calls and other base
registers are outside this subset.

`.extern name, allow_absolute` also permits one later immutable, absolute
32-bit integer definition in an active object section. This emits `EXT_ABS`
and resolves local uses. The checked Motorola `XREF` statement selects
this policy for each name in its list for SDK declarations followed by `EQU`. A label, mutable
assignment, earlier definition or duplicate binding is an error.
See the [ApolloDemo object comparison](motorola-source-migration.md#replace-one-object-in-apollodemo).

#### Static Hunk archives and linking

```asm
.output "build/arith.lib", format=hunklib, sections=code, data, bss
```

Describe the output in the library module and select that module as an assembly
root. A module loaded only through `.use` contributes source to the current root
without writing its library artifact. The PC CLI can select several roots in
one invocation, each with its own section layout.

```sh
opforge -M src -i src/main.asm -i src/arith.asm -i src/io.asm
```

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

For a single archive member, use `exports=first` to publish public address
labels from the first listed section. Code, data, and BSS in the other listed
sections remain in the member, with their relocation targets available to the
entire library. Put the public entry points in the first section.

```asm
.output "build/api.lib", format=hunklib, sections=entry,implementation,data, exports=first
```

References must resolve during assembly and relocation targets must belong
to the selected sections. The Hunk index uses 16-bit longword counts and
member offsets, and 16-bit byte offsets for label definitions. Section
alignment can be up to four bytes.

##### `.linklib`

Both editions can also assemble and link the application in one command.
Declare an archive at module scope. Its exports are available through a namespace.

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

Without an `as` clause, the archive's filename stem supplies the namespace.
A stem that is not a valid identifier requires an alias. An export already
qualified by the filename stem uses the selected namespace in place of that
prefix. Flat exports are qualified by the selected namespace. The linker
matches the exact case-sensitive name recorded in the archive.

For example, `as math` makes the export `arith.answer` available as
`math.answer`. Without an alias, a flat export `Get` in `arith.lib` is
available as `arith.Get`.

Use an explicit binding such as `.linklib "lib/arith.lib", answer=arith.answer`
to expose just that export as `answer` in source. Quote the export name
if it contains characters outside **opForge** identifier syntax. Imported addresses
can be used in supported 32-bit absolute relocation fields.

A module brought in through `.use` can declare its own `.linklib`.
Each path is resolved relative to the declaring file or through an include
root such as `-I`. The linker selects members from the declared archives,
searching for exports in declaration order. The PC CLI's `--dependencies` option
includes the archive files in the build rule.

The optional `from` clause names a module that can produce a missing archive.

```asm
.linklib "lib/arith.lib" from "arith.asm" as arith
```

The assembler first searches for the archive as usual. On a miss, it resolves
the producer source through the same file search and assembles it as a separate
root. The producer must declare a `format=hunklib` output at one of the
locations searched for the archive. For example, a producer assembled from the
project directory can declare `.output "lib/arith.lib", format=hunklib, sections=code`.
The assembler publishes that archive and resumes the caller. The producer's
other output requests are skipped. The clause also works with the filename
namespace shorthand and with explicit `local=export` bindings.

An existing archive is reused even when the producer source has changed or is
unavailable. Delete the archive or assemble the producer explicitly to refresh
it. An invalid archive produces a diagnostic. The automatic producer build runs
in ordinary filesystem assemblies. Prepared Rust API sessions and sessions with
custom I/O can use the declaration with a prebuilt archive.

Both editions accept relative archive paths, including paths found through `-I`.
The **PC edition** also accepts absolute paths within the allowed search roots.
The executable includes only the archive members needed by the program and
their dependencies.

Implementation limits for archive linking:

| Resource | **AmigaOS** | **PC edition** |
|----------|------------|----------------|
| Declared symbol bindings | 127 | No equivalent fixed limit |
| Emitted hunks | 32 | No equivalent fixed limit |
| Input archive size | 1 MiB per archive | No equivalent fixed limit |
| Initialized bytes across linked sections | 1 MiB total | No equivalent fixed limit |

Every usable export in a declared namespace counts toward the binding limit on
**AmigaOS**. These are host implementation limits, not differences in the
`.linklib` directive or member-selection rules.

To link a prebuilt caller object that imports `arith.answer`, use the **PC edition**’s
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

An **opForge** build can also use a library module’s source through `.use` to produce
an integrated executable. The `format=c64os-library` output remains reserved.

#### Exec runtime libraries

A classic **AmigaOS** `.library` is a relocatable Hunk load file with an Exec Resident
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

Build with `opforge arith.asm -M support/amigaos -I support/amigaos` from the
repository root. The macro uses the output basename as the Resident name.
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
the [**AmigaOS** source modules](../native/motorola68000/amigaos/platform/libraries/README.md)
provide named vectors and inline function helpers such as `.exec.openLibrary`,
`.dos.write`, and `.clock.readEClock` when timer is imported as `clock`.
Omit arguments that are already in their ABI registers. Pass `base=a6`
when `A6` already holds the selected library or device base.

Select a library module as a build root to emit its `.library`. The PC CLI
can assemble the library and its caller in one invocation by selecting both
roots with `-i`. The caller opens the separate file at runtime.

On **AmigaOS**, **opForge** uses this mechanism for [`opforge.library`](../native/README.md#runtime-opforgelibrary),
which exposes the assembler request and result API to **AmigaOS** programs.

#### Source-level debugger information

Both editions can attach debugger information to a Hunk executable.

```asm
.output "build/tool.hunk", format=hunk, sections=code, data, debug=full
```

- `debug=line` records source file paths and physical line numbers for emitted
  statements in code sections, including statements from included files.
- `debug=full` adds section-relative labels in code, data and BSS. Use the
  qualified symbol name for a debugger breakpoint, for example `main.worker`.
- Omit `debug` for a plain executable. The option belongs to the source
  `.output` directive.

A debugger that supports Hunk LINE information can use the recorded source file
and line to locate code. One example is the optional
[PUAE Amiga Debugger and Profiler](https://github.com/grahambates/vscode-puae-debugger).
An **AmigaOS** build may record line 4 of `Work:worker.inc`. Opening that
location in a host editor may require matching the debugger's source path to
the recorded path.

**AmigaOS** debug builds replay module source to retain line locations. Ordinary
builds can reuse compiled modules through the OFM cache.

## 9. CLI and tooling reference

### 9.1 Command-line options

**PC edition.** The detailed option list below describes the PC CLI unless noted.
For the **AmigaOS** options, see [§9.2](#92-amigaos-packages-progress-and-incremental-builds)
and the **AmigaOS** executable’s `--help`.

```
opforge [OPTIONS] [INPUT]...
```

The CLI is easiest to read in four groups: how input is discovered, how output
is produced, how diagnostics are rendered, and a smaller set of switches that
adjust assembler behavior.

Inputs:
- `-i, --infile <FILE|FOLDER>`: selects an entry source file or a folder
  containing one. A single positional path is equivalent to `-i INPUT`.
  Do not mix the two forms. Omitted input or `.` selects the current
  folder. A file input uses its stem as the default output base; a folder
  input uses the folder name.
    - Both editions accept `.s` and `.asm` and select a single `main.s` or
      `main.asm` in a folder. Matching is case-insensitive. Try `.s` and
      `.i` for new projects on systems with short filenames.
    - On PC, `-i` is repeatable. A folder also accepts `main.i` and
      `main.inc`. Keep exactly one eligible entry at the top level.
    - AmigaOS accepts one input.
- `--input-asm-ext <EXT>`, `--input-inc-ext <EXT>` (**PC edition**):
  set the accepted assembly and include extension lists, respectively.
  The options are repeatable. Defaults are `s, asm` and `i, inc` when the
  respective list is not set. A direct file uses the assembly list;
  folder entry selection accepts either list. These options do not
  change which extensions are scanned for modules. **AmigaOS** uses its
  built-in extension rules and does not accept these options.
- `-I, --include-path <DIR>`: adds an include search root (repeatable).
  See [textual includes](#71-textual-includes) for filename lookup.
- `-M, --module-path <DIR>`: adds a module search root (repeatable).
  The entry file’s directory comes first; additional roots follow in
  the order specified. On the **PC edition**, directories from
  `OPFORGE_MODULE_PATHS` precede the command-line roots. On **AmigaOS**,
  supply additional module roots with `-M`.
  See [module search and dependency order](#module-search-and-dependency-order).

Outputs:
- `-l, --list [FILE]`: listing output (optional filename).
- `-x, --hex [FILE]`: Intel HEX output (optional filename).
- `-s, --srec [FILE]`: Motorola S-record output (optional filename).
- `--hunk [FILE]`: **AmigaOS** Hunk executable output (optional filename).
- `--hunk-object FILE`: writes a [standalone Hunk object](#standalone-hunk-objects)
  with an implicit CODE section in both editions. On **AmigaOS**, the filename
  is optional and defaults to the derived basename with `.o`; put the input
  before the flag when omitting it. Use a source output declaration for an
  object with named sections.
- `-b, --bin [FILE:ssss:eeee|ssss:eeee|FILE]`: binary image with optional range(s),
  repeatable (`ssss`/`eeee` are 4-8 hex digits).
- `--dependencies <FILE>`: write Makefile-compatible dependency rules.
- `--dependencies-append`: append dependency rules to an existing dependency file.
- `--make-phony`: emit phony targets for dependency paths.
- `--labels <FILE>`: write symbol labels.
- `--vice-labels`: write `--labels` output in VICE-compatible format.
- `--ctags-labels`: write `--labels` output in ctags-compatible format.

For diagnostic flags and exit status, see [§9.4](#94-diagnostics-and-exit-status).

Other options:
- `-o, --outfile <BASE>`: output base name if output filename omitted.
- `-f, --fill <hh>`: fill byte for binary output (hex). Requires binary output. Defaults to `FF`.
- `-g, --go <aaaa>`: execution start address in HEX/S-record output (4-8 hex digits).
  Requires HEX or S-record output.
- `-D, --define <NAME[=VALUE]>`: define a preprocessor name (repeatable).
- `-c, --cond-debug`: include conditional state in listing.
- `--line-numbers`: listing compatibility flag for line-number column (enabled by default).
- `--tab-size <N>`: expand tab characters in listing source column.
- `--verbose-list`: listing compatibility flag (reserved for expanded listing sections).
- `--fmt`: format input files in place (shorthand for `--fmt-write`). Folder inputs and
  root source-file inputs also include linked module files.
- `--fmt-check`: check formatting for input files without writing changes. Folder inputs
  and root source-file inputs include linked module files.
- `--fmt-write`: apply formatter changes in place for input files. Folder inputs and
  root source-file inputs include linked module files.
- `--fmt-stdout`: format exactly one input file and write the result to stdout.
- `--fmt-config <FILE>`: formatter config file path (requires a formatter mode flag).
- `--syntax mot|opforge` sets the build default for source notation.
  A file's [`.syntax` header](#syntax-experimental) takes priority,
  followed by this option, `OPFORGE_SYNTAX` and the built-in `opforge`.
- `--syntax-optimizations vasm-speed` (Desktop and AmigaOS) selects all
  four 68000-family `mot` mappings listed below. They implement a subset
  of vasm's `-opt-speed` and can change instruction sizes and addresses.
  On Desktop the 68080 preset also selects
  [range-dependent branches, PC-relative addresses and shorter immediate forms](motorola-source-migration.md#instruction-and-sdk-helpers).
  AmigaOS implements a [tested subset of these choices](motorola-source-migration.md#native-asset-and-instruction-checks).
  Manual aliases remain fixed.
  The preset is off by default. It leaves CPU, source notation and
  package dialect unchanged. Repeating it or combining it with
  `--syntax-alias` is an error.
- `--syntax-alias HELPER=NAME` (repeatable) selects a reviewed
  statement mapping in the active source profile. The 68000 `mot` choices
  are `SHORT_BEQ=BEQ`, `SHORT_BCS=BCS`, `RESTORE_A=MOVEM.L` and
  [`WORD_FMUL=FMUL.S`](motorola-source-migration.md#moving-classic-instructions-on-the-68080).
  See [instruction helpers](motorola-source-migration.md#instruction-and-sdk-helpers)
  for operand limits. The option never enables the profile by itself.
- `--no-env` skips opForge configuration variables and their validation.
  It leaves explicit options, source directives and the operating system
  environment intact. **AmigaOS** reads only `OPFORGE_SYNTAX`; supply the CPU,
  definitions and other options explicitly. On the **PC edition**, `--cpu`
  overrides `OPFORGE_CPU`, and `-D` overrides matching names in comma-separated
  `OPFORGE_DEFINES`.
- `--cpu <ID>`: select the initial CPU before source parsing (`.cpu` in source
  can still override later). It uses the same case-insensitive canonical names
  and registered aliases as `.cpu`; for example, `6502` resolves to `m6502`.
- `-P, --package-path <DIR>` loads external packages by CPU family from DIR.
- `--opasm-package <FILE>`: load runtime `.opasm` package from FILE and prefer it over
  artifact/bundled package sources.
- `--print-capabilities`: print deterministic capability metadata and exit.
- `--print-cpusupport`: print deterministic CPU support metadata and exit.
- `--pp-macro-depth <N>`: maximum preprocessor macro expansion depth (default `64`, minimum `1`).
- `--max-loop-iterations <N>`: maximum `.for`/`.while` iterations before emitting an
  error (default `65536`, minimum `1`).
- `-h, --help`: print help.
- `-V, --version`: print version.

The default capability and CPU-support reports include the shipped Motorola
68000-family lineage entries through `m68080`.

The following rules are the ones most likely to affect day-to-day invocation:
- If multiple inputs are provided, `-o` must be a directory and explicit output
  filenames are not allowed; each input uses its own base name under the output
  directory.
- An output type is optional with multiple inputs, so validation-only runs are
  supported. The PC CLI writes artifacts only when an output is explicitly
  requested; `-o` provides a base name for requested outputs with omitted
  filenames, but does not request output by itself. The Rust embedding library has a separate default output policy.
- Relative filenames supplied to CLI output flags are resolved from the
  output base’s directory, normally the working directory for a single
  input with no output path override. A literal path in a source
  `.output` directive is relative to the process working directory,
  or to the configured output directory when one is set.
- Formatter mode (`--fmt`, `--fmt-check`, `--fmt-write`, `--fmt-stdout`) requires at
  least one input and cannot be combined with assembler output flags or fixit options.
- `--fmt-stdout` requires exactly one input.
- `-b` without a range emits a binary that spans the emitted output.
- For Intel HEX, `-g` writes a Start Segment Address record for 16-bit values and a
  Start Linear Address record for wider values.
- For S-record output, `-g` writes the start address into the S7/S8/S9 termination
  record; without `-g`, the termination address is zero.
- `--hunk` does not use `-g`; **AmigaOS** executable hunks remain
  loader-relocatable and use the Hunk segment/relocation records emitted by
  the Hunk writer.

### 9.2 **AmigaOS** packages, progress, and incremental builds

**AmigaOS.**

The **AmigaOS** CLI also accepts `--runtime-package FILE` for explicit BS54 input and
`-d/--dialect NAME` to select a package dialect. `--reference-modules`
preserves the shared preparation path. The incremental and scratch options
below are specific to **AmigaOS**. Use the **AmigaOS** executable’s `--help` for supported
input, output, and diagnostic flags.

The default **AmigaOS** package includes the `opforge` executable, its
`cpu-support/` packages and `libs/opforge.library`. Install the matching
library in `LIBS:`. Use the package builder's `--standalone` option for a
self-contained executable. See the [**AmigaOS** build guide](../native/README.md).

The **AmigaOS** CLI enables incremental module reuse by default.
It stores `.ofm` objects and `.ofi` timestamp/publication metadata under
`build/ofm` in the working directory. `--incremental-dir DIR` overrides that
location, and `--rebuild` recompiles modules even when cached objects are fresh.
Final linking reads those same objects: there is no second per-build object
directory. An unchanged module leaves its `.ofm` untouched, while a stale module
replaces its existing object. Replacement writes and closes a temporary file
before publishing the complete object, then publishes its `.ofi` validity metadata.
A cached module retains each alignment boundary, offset and optional fill
byte. Changing the selection of earlier blocks can change the padding without
requiring the module to be recompiled. Older cache entries that lack this
layout are rebuilt automatically. These options belong to the **AmigaOS** CLI.

**AmigaOS** CLI builds use bounded temporary storage in `build/scratch` by default;
`--capture-dir DIR` overrides it. Both scratch and object directories are relative
to the current working directory and are created when needed. For example,
`opforge src` reads `src/main.asm`, uses `src` as its default module/include
root, honors source `.cpu` and `.output` declarations, and reuses `build/ofm`.
An explicit `-I src/debug` adds a search directory; it does not replace the
default root or change object storage.

The **AmigaOS** CLI prints plain module progress to the process error stream
(falling back to its output stream when no error stream is available). Each
`Processing` line identifies a dependency module. Its timed completion says
`Assembled`, `Reused` for an accepted cache hit, or `Deferred` when processing
continues through shared replay. The selected project root goes directly to
shared replay on every build. Only dependencies are candidates for private
compilation and object reuse. Ordinary shared replay reports `Preparing` /
`Prepared` by captured source path; final emission still happens in the link
phase. Module time includes cache validation, compilation when needed, and
object publication; it does not include earlier source discovery. `Linking`/`Linked` covers the shared root assembly and final
output, and `Finished` reports total assembly and cleanup time. Times are elapsed
wall time at AmigaDOS's 50 Hz resolution (0.02 s), not CPU time. A failed build
reports `Failed` instead of a successful completion.

Use `-q` or `--quiet` to suppress this progress and the incremental-count summary.
Errors and cache-unavailable warnings remain visible. There are no terminal
control codes, so redirected progress remains readable. This progress reporting is specific to the **AmigaOS** CLI.

Freshness uses the source/include/asset acquisition timestamps and file sizes,
plus dependency rebuilds. Source contents are not hashed or diffed. Configuration,
tool and package compatibility are checked separately. Discovery, configuration
and final linking still execute; only eligible private-module compilation is
reused. Use one writer per cache directory. Removing the cache forces a fresh
build. See [stored-module interfaces](plans/native-module-interfaces.md) for the
current conservative invalidation and storage limits.

### 9.3 Formatter modes and configuration

**PC edition only.**

The formatter operates in four modes: `--fmt` (in-place, shorthand for
`--fmt-write`), `--fmt-write` (in-place), `--fmt-check` (dry-run), and
`--fmt-stdout` (single file to stdout). Formatter mode cannot be combined with
assembler output flags.

The formatter adjusts layout and casing without changing assembler behavior.

Project-mode formatter resolution:
- `--fmt`, `--fmt-check`, and `--fmt-write` follow the linked module graph for
  directory and root source-file inputs.
- `--fmt-stdout` formats one file and does not expand linked modules.

Formatter config (`--fmt-config`) supports these keys:

```toml
[formatter]
profile = "safe-preserve"            # supported profile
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
- Formatter rewrites update matching same-file label usages, and project-mode
  formatter runs also rewrite selective `.use module (item)` imports plus imported
  symbol references when the defining module changes case.

Example repository formatter config for Motorola 68000 **AmigaOS** work:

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

One practical invocation for the Motorola 68000 **AmigaOS** tree is:

```text
opforge -i native/motorola68000/amigaos/tests/tkvm/tokvm_interpreter.asm \
  --fmt-check \
  --fmt-config .opforgefmt.toml
```

The repository workflow wrapper for supported Motorola 68000 **AmigaOS** roots is:

```text
scripts/workflow/run_native_68000_format_gate.sh
```

### 9.4 Diagnostics and exit status

Diagnostics include a line/column and a highlighted span in listings. Terminal
output may use ANSI colors to highlight the offending region.

An assembly error returns a failing status. Warnings are not errors unless
`--Werror` is set; that option can return a failing status after writing
the requested output.

PC diagnostic options:
- `--format <text|json>`: select diagnostic output format (default: `text`).
- `--diagnostics-style <rustc|classic>`: select diagnostic rendering style (default: `rustc`).
- `-q, --quiet`: suppress diagnostics for successful assembly runs.
- `-E, --error <FILE>`: route diagnostics to file instead of stderr.
- `--error-append`: append diagnostics to `--error` file.
- `--no-error`: disable diagnostic routing.
- `-w, --no-warn`: suppress warning diagnostics.
- `--Wall`: enable all warning classes (reserved for future groups).
- `--Werror`: treat warnings as errors.
- `--fixits-dry-run`: plan machine-applicable fixits without changing source.
- `--apply-fixits`: apply machine-applicable fixits after diagnostics.
- `--fixits-output <FILE>`: write the structured fixit plan as JSON.

Placement diagnostics include:
- `Section referenced by .output must be explicitly placed`
- `contiguous output requires adjacent sections` (gap diagnostic includes range)

## A. Quick reference

### A.1 Directives

<!-- opforge:directives:start -->

- **Scopes and targets:** [`.block`](#block-endblock-bend), [`.endblock`](#block-endblock-bend), [`.bend`](#block-endblock-bend), [`.namespace`](#namespace-endnamespace-endn),<br>
  [`.endnamespace`](#namespace-endnamespace-endn), [`.endn`](#namespace-endnamespace-endn), [`.cpu`](#cpu), [`.syntax`](#syntax-experimental), [`.end`](#end)
- **Symbols and types:** [`.const`](#const-var-set), [`.var`](#const-var-set), [`.set`](#const-var-set), [`.struct`](#struct-endstruct), [`.endstruct`](#struct-endstruct)
- **Address and data:** [`.org`](#org), [`.align`](#align), [`.byte`](#byte-db-dcb), [`.db`](#byte-db-dcb), [`dc.b`](#byte-db-dcb), [`.word`](#word-dw-dcw), [`.dw`](#word-dw-dcw), [`dc.w`](#word-dw-dcw),<br>
  [`.long`](#long-dcl), [`dc.l`](#long-dcl), [`.emit`](#emit)
- **Strings and encoding:** [`.text`](#text), [`.null`](#null), [`.ptext`](#ptext), [`.encoding`](#encoding-enc), [`.enc`](#encoding-enc), [`.encode`](#encode-endencode),<br>
  [`.endencode`](#encode-endencode), [`.cdef`](#cdef), [`.tdef`](#tdef), [`.edef`](#edef)
- **Files and storage:** [`.include`](#include), [`.incbin`](#incbin), [`.ds`](#ds), [`.res`](#res), [`.fill`](#fill-data)
- **Conditionals and selection:** [`.if`](#if-elseif-else-endif), [`.elseif`](#if-elseif-else-endif), [`.else`](#if-elseif-else-endif), [`.endif`](#if-elseif-else-endif), [`.ifdef`](#ifdef-ifndef),<br>
  [`.ifndef`](#ifdef-ifndef), [`.match`](#match-endmatch), [`.case`](#case-default), [`.default`](#case-default), [`.endmatch`](#match-endmatch)
- **Repetition:** [`.for`](#for-endfor), [`.endfor`](#for-endfor), [`.bfor`](#bfor), [`.while`](#while-bwhile-endwhile), [`.endwhile`](#while-bwhile-endwhile), [`.bwhile`](#while-bwhile-endwhile)
- **Validation:** [`.guard`](#guard-endguard), [`.endguard`](#guard-endguard), [`.guardlet`](#optional-captures-with-guardlet), [`.error`](#error), [`.warning`](#warning)
- **Templates and captured source:** [`.macro`](#macro-endmacro-endm), [`.endmacro`](#macro-endmacro-endm), [`.endm`](#macro-endmacro-endm), [`.segment`](#segment-endsegment-ends),<br>
  [`.endsegment`](#segment-endsegment-ends), [`.ends`](#segment-endsegment-ends), [`.statement`](#statement-endstatement), [`.endstatement`](#statement-endstatement), [`.let`](#let), [`.assign`](#assign), [`.iflet`](#iflet),<br>
  [`.splice`](#replay-captured-source-with-splice)
- **Modules:** [`.module`](#module-endmodule), [`.endmodule`](#module-endmodule), [`.use`](#use), [`.pub`](#pub-priv), [`.priv`](#pub-priv), [`.linklib`](#linklib)
- **Placement and output:** [`.region`](#region), [`.place`](#place-pack), [`.pack`](#place-pack), [`.section`](#section-endsection), [`.endsection`](#section-endsection),<br>
  [`.output`](#output-artifact-specification), [`.mapfile`](#mapfile), [`.exportsections`](#exportsections)
- **Root metadata:** [`.meta`](#meta-endmeta), [`.endmeta`](#meta-endmeta), [`.name`](#name-metaname-metaoutputname), [`.version`](#version-metaversion), [`.endoutput`](#output-endoutput-metadata), [`.list`](#list-metaoutputlist),<br>
  [`.hex`](#hex-metaoutputhex), [`.bin`](#bin-metaoutputbin), [`.meta.name`](#name-metaname-metaoutputname), [`.meta.version`](#version-metaversion), [`.meta.output.name`](#name-metaname-metaoutputname),<br>
  [`.meta.output.list`](#list-metaoutputlist), [`.meta.output.hex`](#hex-metaoutputhex), [`.meta.output.bin`](#bin-metaoutputbin), [`.meta.output.fill`](#fill-metaoutputfill-metadata)
- **CPU state:** [`.assume`](#assume), [`.al`](#al-as-xl-xs), [`.as`](#al-as-xl-xs), [`.xl`](#al-as-xl-xs), [`.xs`](#al-as-xl-xs), [`.databank`](#databank-dbank), [`.dbank`](#databank-dbank), [`.dpage`](#dpage),<br>
  [`.fpu`](#fpu), [`.apollo`](#apollo)

<!-- opforge:directives:end -->

The [alphabetical index](#alphabetical-index) also links to the directive
headings. Aliases and closing forms share an entry with their directive family.
The index distinguishes assembler `.var` from [macro-local `.var`](#var-macro-local)
and an artifact `.output` from a [metadata `.output` block](#output-endoutput-metadata).

### A.2 Assignment operators

```
=  :=  :?=  +=  -=  *=  /=  %=  **=  |=  ^=  &=  ||=  &&=  <<=  >>=  ..=  <?=  >?=  x=  .=
```

### A.3 Scope behavior at a glance

The table below compresses the behavior described in [scope and expansion rules](#66-scope-and-expansion-rules) into a single
comparison so you can quickly answer "what kind of scope does this definition
create?" without rereading the full discussion.

| Construct | Definition lookup | Expansion form | Scope impact at call site | Notes |
|-----------|-------------------|----------------|----------------------------|-------|
| `.macro` | Namespace-aware (nearest `.namespace` first, then outer, then global) | Implicit `.block` ... `.endblock` wrapper | Body symbols are local to generated block | Invocation label attaches to generated `.block` line |
| `.segment` | Namespace-aware (same lookup as `.macro`) | Inline expansion (no implicit wrapper) | Body symbols resolve in caller scope | Use explicit `.block` in body if isolation is needed |
| `.statement` | Module keyword registry, flat across blocks/namespaces; `.use` controls imported keys | Inline expansion (no implicit wrapper) | Body symbols resolve in caller scope | Cannot be defined inside `.macro`/`.segment`; statement definitions are not nested |

## B. Intel 8080, 8085, and Z80

### B.1 Selectors

```
.cpu 8080    ; alias for 8085
.cpu 8085
.cpu z80
```

Use these selectors for Intel 8080/8085 syntax and the Z80 dialect surface.

### B.2 Operand notation and dialect examples

This table is a reminder that **opForge** treats dialect differences as syntax
surface over a shared underlying instruction family. The byte encoding is the
same where the instruction semantics line up.

| Operation | 8080/8085 Dialect | Z80 Dialect | Opcode |
|-----------|-------------------|-------------|--------|
| Move register | `MOV A,B` | `LD A,B` | 78 |
| Move immediate | `MVI A,55h` | `LD A,55h` | 3E 55 |
| Load direct | `LDA 1234h` | `LD A,(1234h)` | 3A 34 12 |
| Store direct | `STA 1234h` | `LD (1234h),A` | 32 34 12 |
| Jump | `JMP 1000h` | `JP 1000h` | C3 00 10 |
| Jump if zero | `JZ 1000h` | `JP Z,1000h` | CA 00 10 |
| Call | `CALL 1000h` | `CALL 1000h` | CD 00 10 |
| Return | `RET` | `RET` | C9 |
| Add register | `ADD B` | `ADD A,B` | 80 |
| Add immediate | `ADI 10h` | `ADD A,10h` | C6 10 |

## C. MOS 6502 family

### C.1 Selectors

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

### C.2 Operand notation and examples

Use `lda #$2a` for an immediate, `lda $1234` for an address, and `lda $1234,x` for an indexed operand. The selected CPU determines which forms are available. See [MOS 6502 family examples](../examples/mos6502/).

### C.3 65816 runtime-state directives

65816 notation and addressing support:
- Implements selected 65816 mnemonics and operand forms.
- Includes long memory forms for `ORA`, `AND`, `EOR`, `ADC`, `STA`, `LDA`, `CMP`, and
  `SBC` (`$llhhhh` and `$llhhhh,X`).
- Includes stack-relative forms (`d,S` and `(d,S),Y`) for `ORA`, `AND`, `EOR`, `ADC`,
  `STA`, `LDA`, `CMP`, and `SBC`.
- Includes wide-address output/layout workflows (`.org`, `.region`, `.place`, `.output
  image=...`, HEX/BIN emission).
- Includes `REP`/`SEP`-driven M/X width-state tracking for supported width-sensitive immediate mnemonics.

#### `.assume`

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

#### `.al`, `.as`, `.xl`, `.xs`

These width directives take no operands. `.al` and `.as` select 16-bit and
8-bit accumulator assumptions, respectively. `.xl` and `.xs` select 16-bit
and 8-bit index-register assumptions. The 16-bit forms require `e=0`.

#### `.databank`, `.dbank`

Both set the data-bank assumption from one byte value or `auto`, as with
`.assume dbr=...`. They do not emit instructions.

#### `.dpage`

`.dpage expr` sets the direct-page base assumption to a 16-bit value, as
with `.assume dp=...`.

#### Mode-selection precedence

For ambiguous bank/page-sensitive operands, **opForge** resolves in this order:

1. explicit operand override (`,d`, `,b`, `,k`, `,l`)
2. global `.assume` state (`dbr`, `pbr`, `dp`, plus `e/m/x` for widths)
3. automatic deterministic fallback

**Conservative state invalidation:**

- `PLB` invalidates known `DBR`.
- `PLD` and `TCD` invalidate known `DP`.
- `.assume dbr=auto` / `.assume pbr=auto` clear explicit bank overrides and return
  to inferred bank behavior.

Stack sequences such as `PHK/PLB` and `LDA #imm ... PHA ... PLB` do not
establish known bank state. Use an explicit operand override or a local
`.assume` where encoding depends on that state.

65816 limits:
- PRG load-address prefix remains 16-bit.
- Full automatic banked-state inference is not implemented (`.assume` plus explicit
  overrides provide control).
- Uses checked address arithmetic and explicit diagnostics for overflow/underflow paths
  in placement, linking, and image emission.

## D. Motorola 6800 family

### D.1 Selectors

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

### D.2 Operand notation and examples

Use `lda #$2a` for an immediate and `lda ,x` for a register-indexed memory operand. See [6809 and HD6309 examples](../examples/motorola6800/) for the target-specific forms.

## E. Motorola 68000 family

### E.1 Selectors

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

### E.2 Operand notation and examples

`68010` keeps baseline `68000` addressing. `68020`, `68030`, and `68040`
accept the shipped `68020+` full-extension addressing forms. `68040`
additionally accepts `MOVE16` and rejects `CALLM`, `RTM`, and `MOVEC CAAR`.

The `68080` surface includes Apollo integer, AMMX, and FPU instructions,
D0–D31 integer data registers, V0–V31 vector registers, FP0–FP31 floating-point
registers, and `.fpu 68080`. The target describes the current 128-bit AMMX and
FC floating-point decoder; it does not select historical core encodings.

Common forms include `moveq #7,d0` for an immediate, `move.l (a0)+,d1`
for postincrement, and `move.l 4(a0),d1` for a displacement. The mnemonic
suffix selects the operand size. The allowed extensions depend on the
selected CPU. See the [68000-family examples](../examples/motorola68000/).

### E.3 FPU and Apollo extensions

#### `.fpu`

```
.fpu none
.fpu 68881
.fpu 68882
.fpu 68040
.fpu 68080
```

On Motorola 68000-family CPUs, `.fpu none` disables optional FPU acceptance,
`.fpu 68881` and `.fpu 68882` are legal on `68020` and `68030`, and
`.fpu 68040` is legal on `68040`, while `.fpu 68080` is legal on `68080`.

#### `.apollo`

```
.apollo on
.apollo off
```

On `68080`, both settings are accepted. The CPU selector determines
instruction availability; `.apollo` does not switch between current and
historical decoder encodings.

#### 68080 instruction forms

The hardware notes in this section refer to the A6000 with UniCorn
Core 13020 (EXP48.26) and Core 13035 (EXP48.28). The assembler keeps
the requested register fields even where those cores selected a
different register. Check other core revisions separately.

The upper address registers `A8`–`A15` also have the aliases `B0`–`B7`.
The current decoder defines `LEA`, long `ADDQ`/`SUBQ`, and long `CMP`
forms for these registers, not the historical direct `MOVE.L` or `MOVEA.L`
forms. The assembler rejects those direct transfers. For a scaled brief
index, `LEA 16(A4,D2.L*4),A15` emits `4F 74 2C 10`. Specify the scale
explicitly, including `*1` for an unscaled index. The base and index use
low registers. `CMP.L A15,D24` emits `71 0F C1 87`, including the BANK
prefix for the upper data register. Current vector
arithmetic, splat, pack, and multiple-register operations can use upper
address registers in indirect, postincrement, predecrement, and signed
16-bit displacement memory operands. Hardware qualification is separate.

For two data registers, `MOVE`, `ADD`, `SUB`, `CMP`, `AND`, `OR` and
`EOR` with `.B`, `.W` or `.L` can select D0–D31. opForge adds a BANK
word when either register is above D7. In `EOR.L D15,D16` the prefix
extends the source and destination in that order even though the
instruction places the source in REG and destination in EA. The bytes
are `71 06 BF 80`. Reversing the operands gives `71 09 B1 87`.

For D0–D31, `ADD`, `SUB`, `AND` and `OR` accept a memory operand in
either position. `CMP` takes memory only as the source and `EOR` only
as the destination. Use an explicit `.B`, `.W` or `.L` and `(An)`,
`(An)+` or `-(An)` with A0–A7.
The BANK prefix selects the data register through BB for a memory
source and AA for a memory destination. For example, `ADD.L (A0),D15`
emits `71 01 DE 90`, `CMP.L (A0),D15` emits `71 01 BE 90` and
`ADD.L D15,(A0)` emits `71 04 DF 90`. For `EOR.L D15,(A0)` the
words are `71 04 BF 90`. D0–D7 need no prefix.

On Core 13035 all six operations selected the requested data register
in the tested forms through A0 with D7, D15, D23 and D31. The same
ADD and CMP programs also matched on Core 13020.

On both cores, `SPLATL #imm32,Vn` broadcast the four bytes following
the immediate. Those bytes also executed. Use a register or memory source.
For example, load a constant into D7 and use `SPLATL D7,V8`.
Byte and word immediates worked in the tested cases.

For 68080 `MOVE2.B`, `MOVE2.W`, and `MOVE2.L` transfers, use a
memory effective address and a pair of data or address registers. `MOVE2.W (A1),.pair(D2,D3)` loads the pair
and emits `0E 51 24 03`. `MOVE2.W .pair(D2,D3),(A1)` stores it and emits
`0E 51 2C 03`. On both cores, byte and word postincrement loads into
address registers replaced only the low byte or word. Ordinary `MOVEA.W`
sign-extends.
The tested postincrement cases gave the flags of two consecutive moves.
Avoid depending on the flags across core revisions. Predecrement behavior
is undefined.

For long integer arithmetic, `MULU.L`, `MULS.L`, `DIVU.L`, and
`DIVS.L` accept D0–D31 as single-result data-register destinations.
The source is a data register, immediate, or supported ordinary effective
address. Signed and unsigned 64-bit multiplication and 64/32 division
use a pair written `Dh:Dl` (or `.pair(Dh,Dl)`), for example
`MULS.L D17,D26:D19` or `DIVU.L D17,D26:D19`. The two registers must
be physically distinct; `E9` and `D17` are aliases, not separate registers.
`DIVUL.L` and `DIVSL.L` divide a 32-bit dividend and return a separate
remainder and quotient in `Dr:Dq`. The two data registers must be distinct.
For example, `MULU.L D17,D31:D19` emits `4C 01 36 9F`.

The current 68080 provides `VMOVE8` and `VMOVE16`, and the 16-byte
masked variants `VMOVE16.BM`, `VMOVE16.WM`, `VMOVE16C`,
`VMOVE16C.BM`, and `VMOVE16C.WM`. Use source, destination, and (for
counted forms) the final D0–D31 count register. Apollo's VMOVE8/16
reference lists V registers, `(An)`, `(An)+`, `-(An)`, `d16(An)` and
absolute long sources. The assembler also accepts brief and full-extension
indexed, PC-relative and explicit absolute short sources. Destinations
are V registers, `(An)`, `(An)+`, or `-(An)`. Memory-indirect and 128-bit
immediate operands are not accepted. Mask suffixes skip zero bytes or
transparent `$F81F` words. The count limits write enables and leaves
normal EA updates intact. A count of zero writes nothing, and counts of
16 or more are clamped to 16 bytes.

On Core 13020, direct brief indexed VMOVE16 reads returned unexpected
data at scales 1, 2, 4 and 8. Use a displacement or compute the address
first. With A2 available as scratch, `LEA 0(A0,D3.W*4),A2` followed by
`VMOVE16 (A2),(A1)` copied the expected bytes. The same sequence with
`D3.L*4` also worked.

Use A0–A7 for VMOVE memory operands on both cores. VMOVE8 and VMOVE16
with A10/A11 encoded used A2/A3 for indirect, postincrement,
predecrement and displaced-source tests. The assembler preserves the
requested bank. VLOADM and VSTOREM used A10/A11 in the same tests.

```asm
.cpu 68080
.org 0
    VMOVE16 (A0)+,(A1)+
    VMOVE16.BM V8,(A2)
    VMOVE16C (A6),(A7),D3
```

Classic `MOVE16` remains distinct from the current AMMX operation. The
current decoder does not require source or destination data alignment.

For indexed memory operands that accept full extensions, use an explicit
`.W` or `.L` displacement, for example `4.W(A2,D1.W*2)` or
`6.L(A0,D1.W*4)`. Three-slot syntax allows omitted components:
`(,A2,D1.W*2)` omits the displacement, `(4.W,,D1.L*2)` suppresses
the base, and `(4.W,A2,)` suppresses the index. Do not suppress both
base and index. These forms do not add memory-indirect addressing or
relax the VMOVE destination restrictions.

`MOVEH D3,(A1)+` stores the high word of `D3` and emits `0E 59 38 13`.
`MOVEH` uses word size without a suffix. The package supports both directions
with data or address registers and indirect, postincrement, or predecrement
memory operands.

For the current 68080 decoder, `TEX (An,Ax,Ay*Dm),Dn`
loads a texture byte and `REX Dn,(An,Ax,Ay*Dm)` stores one. `Dm` supplies
the stride. Use A0–A15 for the base, A0–A7 for the coordinates,
and D0–D31 for the stride and data. For example, `TEX (A0,A2,A1*D3),D4` emits
`FE 30 34 3E 90 0A` and `REX D4,(A0,A2,A1*D3)` emits
`FE 30 34 3F 90 0A`. The tested positive 16.16 coordinates used their
integer parts.

On both cores, use A0–A7 for the base and D0–D7 for stride and data.
The D21 stride followed D5, and REX with D17 stored the low byte of D1.
In an earlier A10 test the offset equalled X alone. That test left
A12 unspecified.

On Core 13035, `TEX (A10,A3,A4*D5),D1` and the corresponding REX
used A12 for Y. With A3 = 3.5, A4 = 2.25 and D5 = 6, changing A12
from 0.25 to 3.25 to 5.25 moved the offset from 3 to 21 to 33 bytes.
With A2 as the base, Y followed A4. Also, `TEX (A2,A3,A4*D21),D1`
wrote D1 using bits 31–8 from D17. Avoid relying on preservation of
the destination's high bits with an upper-bank stride or data register.

On the 68080, `BRA`, `BSR` and `Bcc` measure displacement from the
address of the instruction plus two bytes. For an explicit short branch,
use `.B` or `.S` for even displacements from −128 through 126, excluding
zero. Use `.B+` or `.S+` for even displacements from −256 through −132
or 128 through 254. The plus sign must touch the suffix. In `BRA.S +label`
it belongs to the target expression.

The low bit selects the extended range. `BRA.B+ $+130` emits `60 01`
for a displacement of 128. opForge rejects `BRA.B $+3` because the same
bytes would branch to the wrong address. The low bytes `$00` and `$FF`
introduce word and long forms. Use `.W` for displacements 0 and −130.

On the 68080, `DBcc` and `FDBcc` use a 16-bit counter by default or
with `.W`. Use `.L` for a 32-bit counter. When the condition is false,
the instruction decrements the counter and branches unless the result
is all ones at the selected width. A true condition leaves the counter
unchanged and execution continues at the next instruction.

`DBcc` accepts D0–D31. For D8–D31 opForge emits a BANK prefix with
matching source and destination banks. `FDBcc` accepts D0–D7 and needs
the 68080 FPU. The signed displacement is measured from the displacement
word, at instruction + 2 for an ordinary integer counter or + 4 after a
BANK prefix or FPU condition word. Its low bit selects the counter width.
Both widths require an even displacement from −32768 through 32766.

For example, `loop: nop` followed by `dbra.l d0,loop` emits
`4E 71 51 C8 FF FD`. With `dbne.l d31,loop` instead, the two instructions
emit `4E 71 71 0F 56 CF FF FB`.

The 68080 form `CLR.L A1` emits `42 89`. These instruction forms work
with standard opForge notation.

`CLR8 (A0)+` and `CLR16 4(A2)` clear 8 and 16 bytes respectively.
The destination is a writable memory effective address; alignment is not
required. They preserve the condition codes.

The integer MAC unit provides two 48-bit accumulators, `ACC0` and
`ACC1`. The two signed 32-bit operands produce a 64-bit product.
`MAAC <ea>,Dn,ACCn` adds a product and `MSAC <ea>,Dn,ACCn`
subtracts it. The dual-destination forms `MAAAC`, `MASAC`,
and `MSSAC` take a second accumulator operand and respectively
add/add, add/subtract, or subtract/subtract. The multiplier can use a
postfix `<<` or `>>` to shift the product by one bit. These
forms accept the optional `.L` suffix. Identical destinations in
`MAAAC` or `MSSAC` select the single-accumulator operation. Identical
destinations are illegal in `MASAC`. When initializing a multiplier
or transfer count, remember that `MOVEX.L` reverses byte order. Use
`DATALDM` to load an unchanged long from memory.

**Reading an accumulator clears it.** `MOVEC ACC0,D0` returns the
visible 32 bits. On Core 13020 these matched product bits 63–32 in
single-product tests.

Avoid `MOVEC D0,ACC0` for initialization or restore. It assembles,
but Apollo reports that writes had no effect on a V4 test core.
Reading after a write to a cleared ACC0 also gave zero on Core 13020.

The [Apollo MAC notes](https://github.com/ApolloTeam-dev/ApolloKnowledgeBase/blob/c6b8f898b0cf96128edded173359be99cabd4e2f/core/cpu-68080/prm/integer/mac.md#L58-L73)
give a sequence for putting back the visible words. With both
accumulators already cleared, load `D1` with `$80000000` and use
`MSAC D0,D1<<,ACC0` and `MSAC D2,D1<<,ACC1`. These encode as
`4C00 1C24` and `4C02 1C35`. Each subtraction puts the saved value
in bits 63–32. The eight overflow bits and eight low precision bits
are absent from the saved words. This sequence cannot restore the
complete 48-bit state.

On the 68080, classic `MOVE16 (A0)+,(A1)+` emits `F6 20 90 00`.
Current AMMX operations use independent 128-bit registers `V0`–`V31`,
separate from integer data registers D0–D31. Source/middle/destination vector operations use
`VADD.B (ea),Vb,Vd`, `VAND Va,Vb,Vd`, and the other current
vector mnemonics. Pair-producing `UNPACKPIX`, `UNPACKBUSW`,
`MERGEB`, `MERGEW`, and `MERGEL` specify the first destination V
register; it must be even. The second is the next register.

A symbolic PC-relative AMMX source uses the first effective address word
as the PC base, four bytes after the start of the FE/FF instruction.
With an instruction at `$1000` and `table` at `$1010`,
`VAND table(PC),V1,V2` emits `FE 3A 12 08 00 0C`. The same base applies
to brief and full indexed sources. An explicit `.W` or `.L` on the label
selects a full extension. Numeric displacements are already relative.

`STOREMASK V3,D17,(A2)` emits `FE 52 31 04`. The 16-bit scalar data
register mask controls the 16 byte lanes, bit 15 corresponding to
byte zero, and set bits enable writes. `VSTOREM V31,#1,(A2)+` transfers
V31 followed by V0, with a 32-byte pointer advance. Counts in
`VLOADM`, `VSTOREM`, `DATASTM`, `DATALDM`, `ADDRSTM` and `ADDRLDM` use a
literal repeat field 0–31 (1–32 registers); scalar transfers use
four bytes per register and vector transfers use sixteen.
`ADDRSTM A2,#1,(A0)+` stores A2 and A3. `ADDRLDM (A0)+,A10,#1`
loads A10 and A11. Both advance A0 by eight bytes. The address register
list wraps from A15 to A0. For example, `ADDRSTM A14,#3,(A6)+` stores
A14, A15, A0 and A1. Take care with loads that include A7 (SP).

On Core 13035, `DATASTM D30,#3,-(A1)` reduced A1 by 16 and stored
D30, D31, D0 and D1 in ascending memory order. `VSTOREM V30,#3,-(A1)`
reduced A1 by 64 and stored V30, V31, V0 and V1 in that order.

The 68080 target accepts 128-bit vector operations only; it does not
encode 64-bit AMMX, retired texture variants or historical Line-A forms.

For classic addressing, `MOVE.W` and `MOVE.L` from explicit absolute
`.w` or `.l` addresses to `An` select `MOVEA`. With a 68020 or later
package, `move.l (a0,d0.w*4),a0` uses a brief index extension. Use
`.w` or `.l` on the data index and a scale of 1, 2, 4 or 8. The same
form accepts `MOVEA.L`. Single-destination `DIVU.L #value,Dn` and
`DIVS.L #value,Dn` encode the destination in both register fields.

The current 68080 FPU uses independent registers `FP0` through `FP31`.
`FADD`, `FSUB`, `FMUL`, and `FDIV` take three operands. Omit the
suffix for an FP-register source, or use `.L` (signed long integer),
`.S` (binary32), or `.D` (binary64) for an effective-address source.
For example, `FADD FP0,FP1,FP2` emits `FC 00 12 E8`. The current unary
and comparison forms `FSQRT`, `FNEG`, `FABS`, `FCMP`, `FINT` and
`FINTRZ` take a source and destination; `FTST` takes one source.

Use `FLOAD.S (A0)+,FP16` or `FSTORE.D FP20,(A2)` for transfers.
For FP-register copies, use `FLOAD FP0,FP2` or `FLOAD.D FP18,FP31`;
both spellings select a binary64 FP-register source.
`FLOADM.D (A2)+,FP0,#31` and `FSTOREM.D FP18,#2,(A2)+` transfer
32 and 3 registers respectively; the literal repeat field is 0–31,
and register numbering wraps modulo 32. Each register transfers eight
bytes. Current scalar EA encoding accepts ordinary address modes and
D0–D7 for `.L` or `.S`. Upper address registers A8–A15 (B0–B7)
can be encoded for indirect, postincrement, predecrement and signed
16-bit displacement memory operands; multiple-register transfers
accept upper indirect and update modes. Use A0–A7 for FPU memory operands
on both cores. With A10/A11 encoded, double transfers used A2/A3 for
indirect, postincrement, predecrement and displaced-source tests.
Postincrement also selected the low pointers for .L, .S, FADD.D and
two-register FLOADM.D and FSTOREM.D. This applies to the address
registers. Both low and high FP registers were tested.

Use `FSTORERZ.L` for signed and `FSTOREURZ.L` for unsigned
long conversion rounded toward zero. Ordinary displacement, scaled brief indexed, and non-indirect
full-extension indexed address forms are supported for scalar memory operands.

With FPCR zero on both cores, `FINT` rounded 2.5 to 3 and -2.5 to -3.
`FINTRZ` gave 2 and -2. For the binary64 value `$3FF0000018000000`,
`FSTORE.S` produced `$3F800000`. Rounding to nearest would give
`$3F800001`. These observations cover finite inputs with FPCR zero.

For a symbolic PC-relative source on a current 68080 FPU instruction,
the PC base is the address of the first EA extension word, four bytes
after the instruction starts. For example, at `$1000` with `value` at
`$1010`, `FLOAD.L value(PC),FP20` emits `FC BA 40 01 00 0C`. The same
base applies to brief and full indexed operands. The CPU adds the scaled
index at execution. Write `value.W(PC,D1.W*4)` or `value.L(PC,D1.W*4)`
to force a word or long base displacement. A numeric displacement such
as `12(PC)` is already relative and stays 12.

For direct integer or single-precision operands, move values from D8–D31
through a free D0–D7 register. opForge rejects direct upper data registers.
On Core 13020, trying to encode D17 by setting bit 8 of the D1 form still
selects D1. The candidate D9 and D25 encodings select A1. A raw
`FSTORE.L` using either can overwrite the pointer in A1. This restriction
does not limit the separate FP0–FP31 register file.

Use `FMOVE.L` with `FPCR`, `FPSR` or `FPIAR` for control-register
transfers, for example `FMOVE.L FPSR,D0`. These control registers are
distinct from the FP data registers. Do not modify FPCR during ordinary
program execution; control-register state can be saved and restored
during exception handling or task switching. Floating-point branches
and supported transcendental operations such as `FSIN` and `FCOS`
remain available. FP data-register operations use FC encodings,
not classic `FMOVE`, `FMOVEM`, or two-operand arithmetic. BANK is
integer-only. FPU arithmetic and transfer immediates use integer
expressions converted to the specified IEEE-754 format; for example,
`FMUL.S #2,FP1,FP2` emits `FC 3C 12 2B 40 00 00 00`. **AmigaOS** uses
signed 32-bit integer expressions for this conversion.

`MOVEC` accepts D0–D31 and A0–A15 (including the B0–B7 aliases)
for its general register operand. The MOVEC counters `BPC`, `BPW`, `DCH`, `DCM`, `STR`, `STC`, `STB`,
and `MWR` are absent on some recent cores. `IEP3` and its historical
alias `STH` use register code `$00C`. Use the current target forms above for FPU transfers.

#### FPU and MMU operand limits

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
documented programmer-visible instruction surface, but **opForge** does not model
runtime assist behavior or CPU/FPU execution semantics for those operations.

For package-selected call operands, the PC and **AmigaOS** editions require every
argument to have valid syntax, but only consumed arguments need resolved values.
Selected arguments require the correct register class. Empty arguments,
a trailing comma, and incomplete expressions are errors.

Example: with `.cpu 68020` and `.fpu 68881`,
`FSINCOS FP0,.pair(FP6,FP7,missing)` uses the first two pair arguments and
does not require a definition of `missing`. An ordinary use of `missing`
elsewhere still requires its definition.

Reference fixtures under `examples/motorola68000/` include broad FPU surface
examples such as `68020_fpu_allmodes`, `68020_fpu_instruction_catalog`,
`68020_fpu_registers`, `68030_pflush_external_fpu`, and
`68040_integrated_fpu`, alongside 68080-focused fixtures such as
`68080_integer_addressing_matrix`, `68080_ammx_addressing_matrix`,
`68080_fpu_surface`, and `68080_full_additional_surface`, with matching
checked-in outputs under `examples/reference/motorola68000/`.

## F. RISC-V RV32IM

### F.1 Selectors

Select RV32IM with `.cpu rv32i` or `--cpu rv32i`. The selectors `riscv32` and `risc-v32` are aliases.

### F.2 Operand notation, limits, and examples

Operands use `x0` through `x31` or the standard ABI register names. Loads, stores, and `jalr` accept `(offset, base)` or `(base)` for a zero
offset. Conditional branches and `jal` take signed, even byte displacements.
`fence` takes two numeric masks in the range 0 through 15. See the
[RISC-V examples](../examples/riscv32/) for instruction forms. The PC and
**AmigaOS** packages share messages for malformed instruction operands, unsupported
mnemonics, and out-of-range or misaligned values. **AmigaOS** reports include the
source path and line in the platform’s diagnostic format.

## G. **AmigaOS** Hunk symbolic operands and relocations

### G.1 Instruction notation and relocations

This appendix gives the short reader-facing rule for the current executable
Hunk notation boundary.

For `format=hunk`, **opForge** accepts natural bare-symbol instruction spelling
only for the frozen one-symbol subset where:

- there is exactly one relocatable symbol-bearing operand
- the assembler has one canonical absolute-long encoding for that form
- that encoding maps directly onto the current executable `HUNK_RELOC32`
  support

Representative covered forms include:

```asm
.long target
LEA target,A1
MOVE.L D0,target
ADDI.W #1,target
MOVEM.L target,D1/D3
CAS.W D0,D1,target
BFTST target{3:5}
```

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
so `.long $` emits `HUNK_RELOC32` in the PC and **AmigaOS** editions.
All operands of one data statement use its starting address: `.long $,$` emits
two equal addends with separate relocation records. Shared `.emit long,$,$`
follows the same rule. Same-section differences such as `$-label` are absolute;
different section bases do not cancel merely because their numeric offsets match.
Both editions also support `$` in the supported
instruction address forms. `MOVE.L #$,D0` loads the instruction's starting address
and records its longword relocation; `BRA.W $` branches to itself with no Hunk
relocation. Package fixup fields may also combine a relative target with signed
literal constants. Multiple relative fields referencing the same source section
retain Hunk coverage; an unrelocated symbolic absolute field still rejects.
Absolute addends retain that address base, and same-section
differences are absolute. Each instruction captures its own starting PC, even
across reopened or mapped sections.

### G.2 **AmigaOS** placement and mapped sections

On **AmigaOS**, Hunk output also supports literal `.region` bounds and `.place` with power-of-two region, section and
placement alignment. Labels, `$`, branches and internal `.align` use placed
addresses; absolute-long relocation fields and fixup locations remain relative
to their canonical section. Hunk relocation offsets are emitted in ascending
order within each target group, including for mapped material.
Placement order is independent of output order.
Hunk reservation size retains the maximum extent seen during layout, which can
exceed the final initialized payload. The **AmigaOS** assembler supports up to 32 source section
slots, 16 regions, 16 placements and 32 segments in a Hunk image. `.pack` uses
the same placement rules as `.place`. Layout rejects when it exceeds the replay
limit. Flat placement checks its supported alignment rules separately.
On **AmigaOS**, mapped Hunk output appends reachable imported blocks after concrete content, including reopened
concrete sections and BSS reservations. Mapped labels, data `$` and aliases use
the concrete segment identity and include its prefix in their addends and fixup
offsets. Mapped content follows the concrete maximum extent, with zero padding
when that extent exceeds its initialized payload. Layout traversals measure and
stabilize those prefixes; both assembly
passes retain statement order, including mutable symbols and readonly snapshots.
On **AmigaOS**, map configuration permits imports after concrete declarations and uses
up to 16 map rows. A single `map { lower -> app_lower, upper -> app_upper }`
clause may contain multiple pairs. The comma between pairs is optional. Empty
lists, trailing commas and duplicate logical keys reject. Logical fragments and
concrete sections share the 32 source section slots, so 16 disjoint pairs
use all slots. Configuration transfer and final classification share the same
map identities. Concrete mapping targets retain exact case during configuration
and replay (`code -> App` selects `App`); logical lookup retains its existing
case-insensitive identity. The path requires matching section kinds
and bounded layout stabilization; it does not promise general layout convergence.
The **AmigaOS** assembler checks import coverage for each reached logical address.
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

Readonly assignments in the PC and **AmigaOS** editions retain their
relocation meaning: a readonly snapshot of `target+offset` remains an address,
while a snapshot of an absolute mutable value remains an absolute number. Later
changes to the mutable input do not alter the snapshot's value or relocation.
A snapshot of `$+offset` retains the value and section captured at its declaration.
Aliases to these values can be used in data and supported instruction operands;
same-section alias differences are absolute. The **AmigaOS** assembler supports a declaration before
its use that refers to a later label. Unresolved alias chains requiring more than
its two passes, or use before an unresolved alias's declaration, remain outside
the **AmigaOS** subset. Unsupported address arithmetic hidden by aliases is rejected
for Hunk output by both editions’ address checks. Position-based package
projections require an absolute value or one address in the current output
section; multiplying an address or mixing section bases does not supply that
proof. Flat binary output retains evaluated numeric arithmetic.

Expressions with multiple address bases, or a constant minus an address, cannot
be represented by `HUNK_RELOC32` and are rejected for Hunk output; flat binary
output still permits their evaluated numeric values.

Representative explicit-only or unsupported forms include:

```asm
MOVE.L target1,target2
MOVE.L #target+target,D1
MOVE.L (target,A0),D0
```

In practice, if a symbolic instruction form is not part of the frozen
one-symbol executable subset, **opForge** does not guess. It fails explicitly with
either an "explicit `.L` notation required" diagnostic or an "unsupported
symbolic Hunk instruction form in `v0.3`" diagnostic, depending on whether the
shape is ambiguous or outside the supported relocation model.

A `MOVE.L` immediate address with an addend retains its relocation even
with a memory destination, as in `move.l #buffer+4, Frame.Pointer(a0)`.
Absolute memory-to-memory `MOVE.B`, `MOVE.W`, and `MOVE.L` can retain both
address relocations, including independent addends.

The full notation matrix is in
[opForge-amiga-hunk-executable-completeness-spec-v0_3.md](opForge-amiga-hunk-executable-completeness-spec-v0_3.md).

## H. Architecture and package authoring

### H.1 What belongs to which layer

**opForge** separates the language shared by all targets from the notation and
encoding of a particular processor. Windows, macOS, Linux, and **AmigaOS** are
hosts. Intel 8080, MOS 6502, Motorola 6800, Motorola 68000, and RISC-V
RV32IM are built-in target families. See the [CPU-family appendices](#b-intel-8080-8085-and-z80)
for their selectors and forms.

| Layer | Owns | Does not own |
|---|---|---|
| Host and assembly engine | Source acquisition, includes and modules, macro and statement execution, symbol binding, sizing, linking, output and diagnostics | CPU instruction forms |
| Shared language frontend | Labels, scopes, expressions, directives and identifying an instruction’s mnemonic and operand fields | Deciding a CPU addressing mode or encoding |
| Registry and package model | Selecting a compatible family, CPU and dialect, and supplying their definitions or compiled programs | Project layout or output policy |
| Dialect | Mapping a spelling or operand notation to forms understood by the family/CPU | Encoding bytes independently |
| Family | Common registers, operands, instruction forms and encodings | Host file handling and features of other families |
| CPU | Specific capabilities, constraints, extension forms and overrides | A second copy of shared source processing |

A dot-prefixed assembler directive stays in shared language handling: for
example, `.byte`, `.word`, and `.org` are not CPU addressing forms.
Within an instruction, the family’s operand grammar can ask the shared
expression machinery to process a numeric or symbolic subexpression.
Section placement and fixup application need the resulting facts, but do
not invent instruction-set semantics.

### H.2 The assembly workflow on both hosts

**PC edition.** The CLI, language server, and embedding API are front doors
to shared assembler services. The engine resolves preprocessing and modules,
keeps source origins, and prepares a session. The execution path consumes
that session, tracks symbols and section geometry, and prepares the output
plan. The two main pass interfaces are preparation/layout and emission;
the layout pass can revisit source until positions stabilize. Engine modes
can route covered language operations to the Rust implementation, the VM,
or both for comparison. The Rust host can still use package-driven target
processing, so “PC” is not the opposite of “VM.”

**AmigaOS.** The maintained executable’s entry selects 68020
as its *host* instruction set. The shell adapter resolves the user’s input
and initial target, and the assembly driver acquires the package and
coordinates source capture, module configuration and ordering. The **AmigaOS**
frontend and producer publish bound records and module objects rather than
recreating the PC engine’s in-memory structures. Sizing and final emission
operate on those prepared records. Output drivers write the requested
artifacts; the default CLI calls the engine in the matching
`opforge.library`. [**AmigaOS** package and cache options](#92-amigaos-packages-progress-and-incremental-builds)
describe the user-facing controls.

Both editions arrive at target selection, source preparation, layout, and
output through different host implementations. A particular program’s
supported syntax, limits, and output must be checked on the edition that
will run it. An emitted Hunk executable is an output format, not a proof
that the assembler ran on **AmigaOS**.

### H.3 How a family, CPU, and dialect resolve an instruction

The selected CPU determines its family. Selection starts with the
configured/default CPU or an explicit initial selector and follows
executed `.cpu` directives. CPU name lookup is case-insensitive.
If the host allows an explicit dialect override, selection prefers that,
then the CPU’s default dialect, then the family’s canonical dialect.
The override must belong to the family and satisfy any CPU allow-list.
There is no source `.dialect` directive.

Conceptually, an instruction follows this path:

```text
source line -> shared statement routing
            -> family operand grammar and expression subranges
            -> dialect rewrite, where selected
            -> operand resolution / form selection
            -> family or CPU encoding and fixup evidence
            -> section placement / output
```

In the handler path, a family may try a pre-encode from family operands.
Otherwise CPU operand resolution supplies the operands for encoding;
family encoding handles common forms and CPU handlers supply extensions.
The package-driven path compiles the corresponding operand, selector, and
encoding rules into executable programs and tables. This is a division of
responsibility, not a promise that both hosts perform identical calls or
store the same intermediate objects.

The tables below show the practical shape of family inheritance: a base family
defines the common forms, and richer CPUs widen the accepted syntax or mnemonic
set without changing the surrounding assembler model.

**MOS 6502 Family**

Operand syntax extensions:

| Syntax | 6502 (Base) | 65C02 (Extended) |
|--------|-------------|------------------|
| `#$20` | Immediate ✓ | Immediate ✓ |
| `$20` | Zero Page ✓ | Zero Page ✓ |
| `($20,X)` | Indexed Indirect ✓ | Indexed Indirect ✓ |
| `($20),Y` | Indirect Indexed ✓ | Indirect Indexed ✓ |
| `($20)` | ✗ Invalid | Zero Page Indirect ✓ |
| `($1234,X)` | ✗ Invalid | Absolute Indexed Indirect ✓ |

Instruction extensions:

| Instruction | 6502 (Base) | 65C02 (Extended) |
|-------------|-------------|------------------|
| `LDA` | ✓ Base `LDA` modes | ✓ Adds `($zp)` |
| `BRA` | ✗ | ✓ Branch Always |
| `PHX`, `PLX` | ✗ | ✓ Push/Pull X |
| `PHY`, `PLY` | ✗ | ✓ Push/Pull Y |
| `STP`, `WAI` | ✗ | ✓ Stop/Wait |
| `DEC A`/`INC A` | ✗ | ✓ Accumulator mode (`DEA`/`INA` aliases) |
| `BIT #imm`, `BIT zp,X`, `BIT abs,X` | ✗ | ✓ Extended BIT modes |
| `STZ` | ✗ | ✓ Store Zero |
| `TRB`, `TSB` | ✗ | ✓ Test and Reset/Set Bits |
| `BBSn`, `BBRn` | ✗ | ✓ Branch on Bit Set/Reset |
| `RMBn`, `SMBn` | ✗ | ✓ Reset/Set Memory Bit |

**MOS 6502 Family (65816 additions)**

Selected 65816-specific additions:
- `BRL`, `JML`, `JSL`, `RTL`
- `JMP [$nnnn]` (alias for `JML [$nnnn]`)
- `REP`, `SEP`, `XCE`, `XBA`
- `PHB`, `PLB`, `PHD`, `PLD`, `PHK`, `TCD`, `TDC`, `TCS`, `TSC`
- `PEA`, `PEI`, `PER`, `COP`, `WDM`
- `MVN`, `MVP`
- operand forms: `d,S`, `(d,S),Y`, bracketed indirect (`[...]`, `[...,Y]`) for supported instructions
- runtime-state directives: see [65816 runtime-state directives](#c3-65816-runtime-state-directives)

**Intel 8080 Family**

Operand syntax extensions:

| Syntax | 8080/8085 (Base) | Z80 (Extended) |
|--------|------------------|----------------|
| `A`, `B`, `HL` | Register ✓ | Register ✓ |
| `(HL)` | Indirect ✓ | Indirect ✓ |
| `(IX+d)`, `(IY+d)` | ✗ | Indexed forms depend on the instruction |

Instruction extensions:

The Z80 adds `DJNZ`, `JR` (with conditions), `EX`, `EXX`, block operations
(`LDI`, `LDIR`, etc.), bit operations (`BIT`, `SET`, `RES`), and shifts/rotates
including `SLL`. Z80-specific registers include `IX`, `IY`, `IXH`, `IXL`, `IYH`,
and `IYL`.

The [Motorola 68000 appendix](#e-motorola-68000-family) separates the common
forms, later CPU variants, FPU forms and Apollo extensions.
[RISC-V RV32IM](#f-risc-v-rv32im) is a separate family, not a dialect of
another target.

### H.4 The VM boundary and instruction semantics

The runtime is a set of small domain-specific executors. The package
provides programs and tables; the host supplies input, storage, symbol
and address context, and schedules the work.

| Machine or contract | Responsibility |
|---|---|
| TKVM | Tokenizes a source line |
| PRVM | Runs parser programs and handles statement and operand shapes |
| EXVM | Parses or lowers a covered, isolated expression token range |
| EXPR / ExprVM | Evaluates expression bytecode, including typed values where supported |
| Selector / encoding / fixups | Matches forms, encodes selected operands, and carries relocation or fixup evidence |
| Value VM | Normalizes values and applies package-defined constraints |

The expression boundary is significant: the parser passes a pure
expression range to EXVM, not the full CPU operand. Immediate prefixes,
register pairs, m68k postincrement/predecrement, bitfield suffixes and
indirection wrappers belong to the operand grammar. Expression
contracts cover literals, symbols, operators and structured expression
forms within their defined scope; not every host-side AST construct is
an instruction in the VM. On **AmigaOS**, EXVM consumes already-bound tokens.
See the [VM boundary specification](vm-boundary-protocol-v1.md) and
[constrained-runtime ABI](vm-ultimate64-abi-contract-v1.md) for precise
values, requests and failure rules.

### H.5 How CPU support packages are loaded

**PC edition.** Standard PC builds supply built-in runtime packages.
An external portable package tree has
`cpu-support/<family>/common.opasm` plus a per-CPU `.opasm` file.
`--package-path DIR` selects that tree. It takes precedence over
`OPFORGE_OPASM_PACKAGE`, which, like `--opasm-package FILE`, names one
explicit package. Unbundled builds look for `cpu-support/` beside the
executable. The CLI’s installed-package lookup is not an implicit
fallback for low-level library calls; supply an explicit execution
model for standalone helpers where required.

**AmigaOS.** Each family's `common.opn` is a BCM1
dictionary. Each CPU's `.opn` is a BFA2 container with dialect index and
BS54 capsules. The loader reads and validates the packages actually
reached, reusing the family dictionary during preparation and retaining
the needed execution slices for layout. A target embedded in the
executable takes precedence over the external package for that target;
the default package catalogs use external files. Build or deploy the
matching executable, runtime library, and tree as a unit. See
[installation](#install-and-assemble-one-file) and the
[**AmigaOS** build instructions](../native/README.md).

CPU execution metadata can describe the canonical word size, address
bounds, and data byte order through the [CPEX contract](cpu-execution-properties-v2.md).
**AmigaOS** numeric data emission needs the appropriate metadata. Carrying it
does not by itself implement section reservation or layout behavior.

### H.6 Registry interfaces and package authoring

In the PC implementation, `CpuType` identifies a target processor and
`CpuFamily` identifies a stack of related targets. The
[built-in family stacks](../crates/opforge-families/src/lib.rs) assemble
the registry used by engine and package-build tools.

| Interface | Responsibility |
|---|---|
| `FamilyModule` | Identifies the family and provides common forms, tables, handler and canonical dialect |
| `CpuModule` | Identifies the CPU, its family, default dialect, and its own forms, handler and optional validation |
| `DialectModule` | Identifies a family-owned dialect and supplies rewrites |
| `AsmRegistry` and `ResolvedPipeline` | Register providers and select a compatible stack |
| `FamilyHandler` and `CpuHandler` | Resolve operands and handle family-common or CPU-specific instruction work using assembler context |

See the actual [registry interfaces](../crates/opforge-registry/src/registry.rs)
and [handler interfaces](../crates/opforge-registry/src/family.rs)
for the full contracts. The portable and **AmigaOS** builds derive their
runtime data from that model; the **AmigaOS** executable does not run these
Rust interfaces.

When authoring or extending a package:

1. Put shared instructions, forms and registers in family definitions.
2. Put CPU-only forms, overrides and constraints in the CPU overlay.
3. Put alternate spellings and syntax transforms in the dialect; test
   that they select the same canonical form where intended.
4. Keep language and output policies in shared processing. Test operand
   selection, encoding, address/fixup behavior, and equivalent dialect
   spellings with focused fixtures.
5. Export the portable package tree with `make build-vm-package` or
   run the [**AmigaOS** package builder](../native/README.md).
   Validate the emitted data and compare the affected behavior through
   the intended execution paths. Host parity checks do not replace a
   fresh run of the **AmigaOS** build on its target host.

For implementation detail, see the [Code Guide](code-guide/README.md)
and [CPU family extension guide](libopforge-cpu-family-extension-guide.md).

## Alphabetical index

Each entry links to its reference section. CLI flags are indexed without their
leading hyphens; directives without their leading dot.

### Symbols and numbers

- [`# (immediate operands)`](#25-operand-notation)
- [`$ (hexadecimal and current address)`](#31-integer-literals-and-bases)
- [`* =`](#41-program-counter-and-alignment)
- [45GS02](#c-mos-6502-family)
- [6502](#c-mos-6502-family)
- [65816](#c-mos-6502-family)
- [65C02](#c-mos-6502-family)
- [68000](#e-motorola-68000-family)
- [68020](#e-motorola-68000-family)
- [68080](#e-motorola-68000-family)
- [6809](#d-motorola-6800-family)
- [68881](#e3-fpu-and-apollo-extensions)
- [68882](#e3-fpu-and-apollo-extensions)
- [8080](#b-intel-8080-8085-and-z80)
- [8085](#b-intel-8080-8085-and-z80)

### A

- [addressing modes](#25-operand-notation)
- [aliases](#73-importing-modules-with-use)
- [`.al`](#al-as-xl-xs)
- [`.align`](#align)
- [alignment](#41-program-counter-and-alignment)
- [**AmigaOS** installation](#install-and-assemble-one-file)
- [AMMX](#e-motorola-68000-family)
- [Apollo](#e3-fpu-and-apollo-extensions)
- [`.apollo`](#apollo)
- [`--apply-fixits`](#94-diagnostics-and-exit-status)
- [`.as`](#al-as-xl-xs)
- [`.assign`](#assign)
- [assignment](#33-constants-variables-and-assignments)
- [`.assume`](#assume)
- [authored errors](#55-guards-errors-and-warnings)

### B

- [`-b`](#91-command-line-options)
- [bank state](#c3-65816-runtime-state-directives)
- [`.bend`](#block-endblock-bend)
- [`.bfor`](#bfor)
- [`--bin`](#91-command-line-options)
- [`.bin (metadata)`](#bin-metaoutputbin)
- [binary literals](#31-integer-literals-and-bases)
- [binary output](#83-output-specifications)
- [`.block`](#block-endblock-bend)
- [booleans](#32-strings-escapes-and-booleans)
- [BS54](#92-amigaos-packages-progress-and-incremental-builds)
- [BSS](#81-named-sections)
- [`.bwhile`](#while-bwhile-endwhile)
- [`.byte`](#byte-db-dcb)
- [byte order](#42-numeric-data-and-byte-order)

### C

- [`-c`](#91-command-line-options)
- [`.callerpath()`](#callerpath)
- [capture validation](#64-macro-local-bindings-and-capture-validation)
- [`--capture-dir`](#92-amigaos-packages-progress-and-incremental-builds)
- [captured source](#63-structured-macro-bodies)
- [`.case`](#case-default)
- [`.cdef`](#cdef)
- [CLI flags](#91-command-line-options)
- [colon after labels](#22-labels-and-references)
- [`--cond-debug`](#91-command-line-options)
- [conditional assembly](#51-conditional-assembly-and-symbol-presence)
- [`.const`](#const-var-set)
- [constants](#33-constants-variables-and-assignments)
- [`--cpu`](#91-command-line-options)
- [`.cpu`](#cpu)
- [CPU packages](#h-architecture-and-package-authoring)
- [CPU selection](#26-target-selection-and-end-of-source)
- [`--ctags-labels`](#91-command-line-options)

### D

- [`-D`](#91-command-line-options)
- [`-d`](#92-amigaos-packages-progress-and-incremental-builds)
- [data directives](#42-numeric-data-and-byte-order)
- [`.databank`](#databank-dbank)
- [`.db`](#byte-db-dcb)
- [dc.b](#42-numeric-data-and-byte-order)
- [dc.l](#42-numeric-data-and-byte-order)
- [dc.w](#42-numeric-data-and-byte-order)
- [debug=line and debug=full](#source-level-debugger-information)
- [`.dbank`](#databank-dbank)
- [`.default`](#case-default)
- [`--define`](#91-command-line-options)
- [`--dependencies`](#91-command-line-options)
- [`--dependencies-append`](#91-command-line-options)
- [PC installation](#install-and-assemble-one-file)
- [diagnostics](#94-diagnostics-and-exit-status)
- [`--diagnostics-style`](#94-diagnostics-and-exit-status)
- [`--dialect`](#92-amigaos-packages-progress-and-incremental-builds)
- [`.dpage`](#dpage)
- [`.ds`](#ds)
- [`.dw`](#word-dw-dcw)
- [`dc.b`](#byte-db-dcb)
- [`dc.l`](#long-dcl)
- [`dc.w`](#word-dw-dcw)

### E

- [enum-like named constants](#enum-like-named-constants)

- [`-E`](#94-diagnostics-and-exit-status)
- [`.edef`](#edef)
- [`.else`](#if-elseif-else-endif)
- [`.elseif`](#if-elseif-else-endif)
- [`.emit`](#emit)
- [`.enc`](#encoding-enc)
- [`.encode`](#encode-endencode)
- [`.encoding`](#encoding-enc)
- [`.end`](#end)
- [`.endblock`](#block-endblock-bend)
- [`.endencode`](#encode-endencode)
- [`.endfor`](#for-endfor)
- [`.endguard`](#guard-endguard)
- [`.endif`](#if-elseif-else-endif)
- [`.endm`](#macro-endmacro-endm)
- [`.endmacro`](#macro-endmacro-endm)
- [`.endmatch`](#match-endmatch)
- [`.endmeta`](#meta-endmeta)
- [`.endmodule`](#module-endmodule)
- [`.endn`](#namespace-endnamespace-endn)
- [`.endnamespace`](#namespace-endnamespace-endn)
- [`.endoutput`](#output-endoutput-metadata)
- [`.ends`](#segment-endsegment-ends)
- [`.endsection`](#section-endsection)
- [`.endsegment`](#segment-endsegment-ends)
- [`.endstatement`](#statement-endstatement)
- [`.endstruct`](#struct-endstruct)
- [`.endwhile`](#while-bwhile-endwhile)
- [`--error`](#94-diagnostics-and-exit-status)
- [`.error`](#error)
- [`--error-append`](#94-diagnostics-and-exit-status)
- [escape sequences](#32-strings-escapes-and-booleans)
- [Exec runtime library](#exec-runtime-libraries)
- [exit status](#94-diagnostics-and-exit-status)
- [`.export`](#standalone-hunk-objects)
- [`.extern`](#standalone-hunk-objects)
- [`.exportsections`](#exportsections)
- [expressions](#34-operators-precedence-and-conditional-expressions)

### F

- [`-f`](#91-command-line-options)
- [field offsets](#36-struct-definitions-and-size-queries)
- [`--fill`](#91-command-line-options)
- [`.fill`](#fill-data)
- [first assembly](#install-and-assemble-one-file)
- [`--fixits-dry-run`](#94-diagnostics-and-exit-status)
- [`--fixits-output`](#94-diagnostics-and-exit-status)
- [`--fmt`](#93-formatter-modes-and-configuration)
- [`--fmt-check`](#93-formatter-modes-and-configuration)
- [`--fmt-config`](#93-formatter-modes-and-configuration)
- [`--fmt-stdout`](#93-formatter-modes-and-configuration)
- [`--fmt-write`](#93-formatter-modes-and-configuration)
- [`.fill (metadata)`](#fill-metaoutputfill-metadata)
- [`.for`](#for-endfor)
- [`--format`](#94-diagnostics-and-exit-status)
- [formatter](#93-formatter-modes-and-configuration)
- [forward constants](#33-constants-variables-and-assignments)
- [forward labels](#22-labels-and-references)
- [forward values](#54-forward-values-and-layout-dependent-decisions)
- [FPU](#e3-fpu-and-apollo-extensions)
- [`.fpu`](#fpu)

### G

- [`-g`](#91-command-line-options)
- [`--go`](#91-command-line-options)
- [`.guard`](#guard-endguard)
- [`.guardlet`](#optional-captures-with-guardlet)

### H

- [`-h`](#91-command-line-options)
- [HD6309](#d-motorola-6800-family)
- [`--help`](#91-command-line-options)
- [`--hex`](#91-command-line-options)
- [`.hex (metadata)`](#hex-metaoutputhex)
- [hexadecimal](#31-integer-literals-and-bases)
- [`--hunk`](#91-command-line-options)
- [`--hunk-object`](#standalone-hunk-objects)
- [Hunk executables](#85-hunk-executables-and-libraries)
- [Hunk memory attributes](#81-named-sections)
- [Hunk relocation limits](#g-amigaos-hunk-symbolic-operands-and-relocations)
- [Hunk symbolic operands](#g-amigaos-hunk-symbolic-operands-and-relocations)
- [hunklib](#static-hunk-archives-and-linking)

### I

- [`-I`](#91-command-line-options)
- [`-i`](#91-command-line-options)
- [`.if`](#if-elseif-else-endif)
- [`.ifdef`](#ifdef-ifndef)
- [`.iflet`](#iflet)
- [`.ifndef`](#ifdef-ifndef)
- [immediate operands](#25-operand-notation)
- [imports](#73-importing-modules-with-use)
- [`.incbin`](#incbin)
- [`.include`](#include)
- [`--include-path`](#91-command-line-options)
- [incremental builds](#92-amigaos-packages-progress-and-incremental-builds)
- [`--incremental-dir`](#92-amigaos-packages-progress-and-incremental-builds)
- [indexing](#35-ranges-lists-and-compile-time-builtins)
- [`--infile`](#91-command-line-options)
- [`--input-asm-ext`](#91-command-line-options)
- [`--input-inc-ext`](#91-command-line-options)
- [integer literals](#31-integer-literals-and-bases)
- [Intel HEX](#84-flat-images-load-addresses-maps-and-listings)
- [`.isset`](#isset)

### L

- [language server (LSP)](#set-up-editor-support-pc)

- [`-l`](#91-command-line-options)
- [label style](#93-formatter-modes-and-configuration)
- [`--labels`](#91-command-line-options)
- [labels](#22-labels-and-references)
- [layout-dependent decisions](#54-forward-values-and-layout-dependent-decisions)
- [`.len (captured bodies)`](#63-structured-macro-bodies)
- [`.len (lists, ranges, and strings)`](#len)
- [`.len (struct types)`](#36-struct-definitions-and-size-queries)
- [`.let`](#let)
- [lexical lookup](#24-namespaces-and-name-lookup)
- [`--line-numbers`](#91-command-line-options)
- [link subcommand](#static-hunk-archives-and-linking)
- [`.linklib`](#linklib)
- [`--list`](#91-command-line-options)
- [`List<T>` parameters](#typed-list-parameters)
- [`List<Instruction>`](#63-structured-macro-bodies)
- [`.list (metadata)`](#list-metaoutputlist)
- [listing](#84-flat-images-load-addresses-maps-and-listings)
- [lists](#35-ranges-lists-and-compile-time-builtins)
- [load address](#84-flat-images-load-addresses-maps-and-listings)
- [local scope](#23-local-scopes)
- [`.long`](#long-dcl)
- [loops](#53-repetition-and-scoped-loops)

### M

- [`-M`](#91-command-line-options)
- [`.macro`](#macro-endmacro-endm)
- [macro parameters](#62-parameters-substitution-and-name-lookup)
- [macros](#61-macros-and-segments)
- [`--make-phony`](#91-command-line-options)
- [map file](#84-flat-images-load-addresses-maps-and-listings)
- [`.mapfile`](#mapfile)
- [`.match`](#match-endmatch)
- [`--max-loop-iterations`](#91-command-line-options)
- [MEGA65](#c-mos-6502-family)
- [`.meta`](#meta-endmeta)
- [metadata](#75-root-metadata-and-project-defaults)
- [`.meta.name`](#name-metaname-metaoutputname)
- [`.meta.output.bin`](#bin-metaoutputbin)
- [`.meta.output.fill`](#fill-metaoutputfill-metadata)
- [`.meta.output.hex`](#hex-metaoutputhex)
- [`.meta.output.list`](#list-metaoutputlist)
- [`.meta.output.name`](#name-metaname-metaoutputname)
- [`.meta.version`](#version-metaversion)
- [`.module`](#module-endmodule)
- [module configuration](#74-module-configuration-and-resolution-order)
- [module search path](#74-module-configuration-and-resolution-order)
- [`--module-path`](#91-command-line-options)
- [modules](#72-modules-and-root-input)

### N

- [`.name`](#name-metaname-metaoutputname)
- [`.namespace`](#namespace-endnamespace-endn)
- [`--no-env`](#91-command-line-options)
- [`--no-error`](#94-diagnostics-and-exit-status)
- [`--no-warn`](#94-diagnostics-and-exit-status)
- [`.null`](#null)

### O

- [`-o`](#91-command-line-options)
- [octal](#31-integer-literals-and-bases)
- [OFM](#92-amigaos-packages-progress-and-incremental-builds)
- [`--opasm-package`](#91-command-line-options)
- [operands](#25-operand-notation)
- [operators](#34-operators-precedence-and-conditional-expressions)
- [opforge.library](#92-amigaos-packages-progress-and-incremental-builds)
- [`.org`](#org)
- [`--outfile`](#91-command-line-options)
- [`.output`](#output-artifact-specification)
- [output formats](#83-output-specifications)
- [`.output (metadata)`](#output-endoutput-metadata)

### P

- [`-P`](#91-command-line-options)
- [`.pack`](#place-pack)
- [package authoring](#h-architecture-and-package-authoring)
- [`--package-path`](#91-command-line-options)
- [`.place`](#place-pack)
- [placement](#82-regions-placement-and-section-maps)
- [`--pp-macro-depth`](#91-command-line-options)
- [precedence](#34-operators-precedence-and-conditional-expressions)
- [`prepare=`](#83-output-specifications)
- [preprocessor](#preprocessor-definitions-and-symbol-presence)
- [PRG](#84-flat-images-load-addresses-maps-and-listings)
- [`--print-capabilities`](#91-command-line-options)
- [`--print-cpusupport`](#91-command-line-options)
- [`.priv`](#pub-priv)
- [program counter](#41-program-counter-and-alignment)
- [project root](#72-modules-and-root-input)
- [`.ptext`](#ptext)
- [`.pub`](#pub-priv)

### Q

- [`-q`](#94-diagnostics-and-exit-status)
- [qualified names](#24-namespaces-and-name-lookup)
- [quick start](#install-and-assemble-one-file)
- [`--quiet`](#94-diagnostics-and-exit-status)

### R

- [ranges](#35-ranges-lists-and-compile-time-builtins)
- [`--rebuild`](#92-amigaos-packages-progress-and-incremental-builds)
- [`--reference-modules`](#92-amigaos-packages-progress-and-incremental-builds)
- [`.region`](#region)
- [regions](#82-regions-placement-and-section-maps)
- [relocations](#85-hunk-executables-and-libraries)
- [repetition](#53-repetition-and-scoped-loops)
- [`.res`](#res)
- [reserved storage](#44-binary-inclusion-reservations-and-fill)
- [Resident tag](#exec-runtime-libraries)
- [RISC-V](#f-risc-v-rv32im)
- [runtime libraries](#exec-runtime-libraries)
- [`--runtime-package`](#92-amigaos-packages-progress-and-incremental-builds)
- [RV32IM](#f-risc-v-rv32im)

### S

- [`-s`](#91-command-line-options)
- [S-record](#84-flat-images-load-addresses-maps-and-listings)
- [`.section`](#section-endsection)
- [section maps](#82-regions-placement-and-section-maps)
- [section selection](#83-output-specifications)
- [sections](#81-named-sections)
- [`.segment`](#segment-endsegment-ends)
- [segments](#61-macros-and-segments)
- [`.set`](#const-var-set)
- [source stepping](#source-level-debugger-information)
- [`.splice`](#replay-captured-source-with-splice)
- [`.split`](#split)
- [`--srec`](#91-command-line-options)
- [`--standalone`](#92-amigaos-packages-progress-and-incremental-builds)
- [`.statement`](#statement-endstatement)
- [static archives](#static-hunk-archives-and-linking)
- [strings](#32-strings-escapes-and-booleans)
- [`.struct`](#struct-endstruct)
- [structs](#36-struct-definitions-and-size-queries)
- [structured bodies](#63-structured-macro-bodies)
- [substitution](#62-parameters-substitution-and-name-lookup)
- [`.syntax`](#syntax-experimental)
- [`--syntax`](#91-command-line-options)

### T

- [`--tab-size`](#91-command-line-options)
- [`.tdef`](#tdef)
- [ternary operator](#34-operators-precedence-and-conditional-expressions)
- [`.text`](#text)
- [text encoding](#43-strings-and-text-encoding)
- [textual inclusion](#71-textual-includes)
- [typed operands](#65-statement-patterns-and-typed-operands)

### U

- [`.use`](#use)

### V

- [`-V`](#91-command-line-options)
- [`.var (assembler variable)`](#const-var-set)
- [`.var (macro local)`](#var-macro-local)
- [variables](#33-constants-variables-and-assignments)
- [`--verbose-list`](#91-command-line-options)
- [`--version`](#91-command-line-options)
- [`.version`](#version-metaversion)
- [`--vice-labels`](#91-command-line-options)
- [visibility](#pub-priv)
- [VM boundary](#h-architecture-and-package-authoring)

### W

- [`-w`](#94-diagnostics-and-exit-status)
- [`--Wall`](#94-diagnostics-and-exit-status)
- [`.warning`](#warning)
- [warnings](#94-diagnostics-and-exit-status)
- [`--Werror`](#94-diagnostics-and-exit-status)
- [`.while`](#while-bwhile-endwhile)
- [`.word`](#word-dw-dcw)

### X

- [`-x`](#91-command-line-options)
- [`.xl`](#al-as-xl-xs)
- [`.xs`](#al-as-xl-xs)
