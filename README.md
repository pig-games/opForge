# opForge

opForge is a multi-target assembler with expressions, directives, macros, and true modules with visibility control alongside textual includes (`.include`).

[Install the binaries](#installation) and [assemble your first program](#quick-start)
on Desktop or AmigaOS. The [reference manual](documentation/opForge-reference-manual.md)
and [PDF](documentation/opForge-reference-manual.pdf) are in both packages.

It currently ships builtin support for:
- Intel 8080 family processors: 8080 alias, 8085, and Z80
- MOS 6502 family processors: 6502, 65C02, 65816, and 45GS02
- Motorola 6800 family processors: 6809 and HD6309
- Motorola 68000 family processors: `68000`, `68010`, `68020`, `68030`, `68040`, and `68080` with the corresponding `m68000`/`mc68000` through `m68080`/`mc68080` aliases
- RISC-V 32-bit integer instructions (RV32I and RV32M), selected with `--cpu rv32i` or `.cpu rv32i` in the Rust and native assemblers.

CPU names are case-insensitive. The CLI `--cpu` option and source-level `.cpu`
directive use the same registered aliases; for example, `6502` and `m6502`
select the same baseline MOS 6502 pipeline.

For new projects, we recommend **`.s` for assembly and `.i` for includes**.
Each saves two characters on systems with short filenames. Existing `.asm`
and `.inc` files work alongside them. Extension matching is case-insensitive
and does not select a CPU or source syntax.

- Pass a `.s` or `.asm` file directly, for example `opforge main.s`.
- For a directory, keep exactly one of `main.s`, `main.asm`, `main.i` or
  `main.inc` at the top level. On both editions, `--input-asm-ext` and
  `--input-inc-ext` replace the respective input lists.
- Both editions discover modules with all four extensions. Avoid giving two
  files the same module name, even if they have different extensions.

Both editions support [explicit alignment padding](documentation/opForge-reference-manual.md#align).
Use `.align 2, 0` to emit a zero byte at an odd address, or `.align 4, $ff, 2`
to fill with `FF` until the address is two bytes past a multiple of four.
The one-operand form keeps its existing gap behaviour.

For a mixed source build on AmigaOS, use `--syntax mot` with a 68000-family
CPU and put [`mot.i`](support/compat/mot.i) beside the entry file or in a
module directory selected by `-M`. The [native subset](documentation/motorola-source-migration.md#native-subset)
includes data, alignment and caller-relative file statements. On both
editions, the nine `SECTION` forms in `mot.i` call one private segment to
close the previous section before selecting the next kind and memory class. The
assembler closes the last section at module end or root EOF. Mixing Motorola
`SECTION` with manual `.endsection` is unsupported. For explicit placement,
use [paired opForge section blocks](documentation/motorola-source-migration.md#explicit-section-placement).

`DS.B/W/L` reserves space in BSS and emits zeros elsewhere. See the
[three-section example](tools/fixtures/mot/sections.s).

For the wider Desktop feature set, see the
[experimental Motorola source migration guide](documentation/motorola-source-migration.md).
Its [bundled compatibility module](documentation/motorola-source-migration.md#using-the-compatibility-module)
automatically provides checked `XDEF`, `XREF`, `INCLUDE`, `INCBIN`, `EVEN`, `CNOP`, `DC.B/W/L`, `DCB.B/W/L`
and `DS.B/W/L` statements. `XDEF` and `XREF` accept
[lists of names](documentation/opForge-reference-manual.md#iterating-over-names).
A single `DC.W` can emit a table of forward references and `DC.L` preserves
relocations for external addresses. The module also supplies selected DevPac field macros and
explicit short branch and restore aliases. The [ApolloDemo comparison](documentation/motorola-source-migration.md#apollodemo-field-check)
covers all four original assembly files and their DevPac includes. With
explicit `--syntax-alias` choices the clean GCC build produces the same
executable as patched vasm, without edits to the project or its Makefile.
For a full assembly-only Hunk project see the
[ApolloInvaders build and comparison](documentation/motorola-source-migration.md#apolloinvaders-field-check)
with the Desktop 68080 `--syntax-optimizations vasm-speed` preset.

For ApolloDemo, match `--hunk-object` and `--syntax-alias` in the
[VS Code workspace settings](documentation/motorola-source-migration.md#editor-actions)
to validate exports and instruction widths while editing.
[Expand the `mot.i` statements in VS Code](documentation/motorola-source-migration.md#expand-statement-in-place)
without adding `.use compat.mot`. Preview data and padding expansions or compare binary images with
[the Python tool](documentation/motorola-source-migration.md#verify-a-batch-from-python).
Both PC and AmigaOS support
[typed data lists](documentation/opForge-reference-manual.md#typed-list-parameters)
in your own statements, macros and segments on any CPU. Iterate over
[`List<ident>`](documentation/opForge-reference-manual.md#iterating-over-names),
create a label per call with [`.unique()`](documentation/opForge-reference-manual.md#invocation-local-identifiers)
and check data widths with [`.checked(...)`](documentation/opForge-reference-manual.md#checked-data-fields).
Use
[`.callerpath()`](documentation/opForge-reference-manual.md#callerpath)
to resolve an include beside the template call. Use
`List<Instruction>` for captured source and
[`.warning`](documentation/opForge-reference-manual.md#warning) for nonfatal diagnostics.

Motorola 68000-family support now spans the shipped CPU lineage from `68000`
through `68080`. `68010` keeps baseline `68000` addressing, `68020`/`68030`/
`68040` add the shipped `68020+` full-extension addressing surface, and
`68040` adds `MOVE16` while rejecting `CALLM`, `RTM`, and `MOVEC CAAR`.

The shipped `68080` surface now includes the full currently documented integer,
AMMX, and legacy FPU assembler-visible families in scope for this revision,
including E/B register namespaces and `.fpu 68080`. `.cpu 68080` defaults to
the Apollo-enabled full profile; `.apollo on` is accepted as an explicit no-op,
and `.apollo off` is rejected deterministically because strict compatibility
mode is not implemented in this full-profile build.

The current MMU scope remains intentionally narrow: `PFLUSH` is accepted on
`68030` and `68040`, and the existing `68040` MMU-related `MOVEC` register
surface stays available. Broader PMMU/MMU families remain out of scope.

The current FPU scope is selector-driven and assembler-only. `.fpu 68881` and
`.fpu 68882` enable the external coprocessor surface on `68020` and `68030`,
while `.fpu 68040` enables the integrated `68040` core FPU subset on `68040`.
That integrated path intentionally excludes external-coprocessor-only
`FSIN`-class transcendental and extended-math mnemonics. opForge assembles the
documented programmer-visible instruction surface and keeps runtime execution
semantics out of scope.

The shipped Motorola 68000 example set now includes focused FPU fixtures such as
`68020_fpu_allmodes`, `68020_fpu_instruction_catalog`,
`68020_fpu_registers`, `68030_pflush_external_fpu`, and
`68040_integrated_fpu`, alongside 68080-focused fixtures such as
`68080_integer_addressing_matrix`, `68080_ammx_addressing_matrix`,
`68080_fpu_surface`, and `68080_full_additional_surface`, so the current
680x0 surface is visible in checked-in source and reference outputs.

AmigaOS Hunk executable output is available both through in-source
`.output ..., format=hunk` directives and through the CLI shorthand
`--cpu 68000 --hunk ...` for flat 68000-family sources.
Use `debug=line` on a Hunk output directive for source-level stepping, or
`debug=full` to include named labels for debugger breakpoints.
Desktop and AmigaOS write [standalone Hunk objects](documentation/opForge-reference-manual.md#standalone-hunk-objects)
from flat sources. Use `opforge routine.s --hunk-object` for `routine.o`,
or supply the exact output name with `opforge routine.s --hunk-object answer`.
For explicit sections use
`.output "routine.o", format=hunk-object, sections=text,gfx,work`.
Use `.export` and `.extern` for exact external names.
Rust and Native also write indexed static Amiga link libraries with
`.output ..., format=hunklib, sections=...`.
Use `members=sections` to make each section independently linkable.
The Rust CLI links relocatable Hunk objects and static libraries with
`opforge link caller.o --library arith.lib -o app.hunk`.
Use `.linklib "arith.lib"` or `.linklib "arith.lib" as arith` in source
and call `arith.answer` to assemble and link a Hunk executable in one
Rust or Native CLI invocation.
Add `from "arith.asm"` after the archive path to assemble its producing module
when the archive is missing.
For runtime AmigaOS `.library` files, use the
[Exec library source include](support/amigaos/exec_library.i) with
`format=hunk` to emit the Resident tag, version and function vectors.

The current executable Hunk notation surface is now frozen as an explicit
documented `v0.3` matrix. Natural bare-symbol forms such as `LEA label,A1`,
`MOVE.L D0,label`, `ADDI.W #1,label`, and `BFTST label{3:5}` are supported for
the documented one-symbol subset; richer multi-symbol or addended instruction
forms remain explicit-only or unsupported until a later spec revision. The
full boundary is described in the
[reference manual](documentation/opForge-reference-manual.md) and the
[v0.3 Hunk executable completeness spec](documentation/opForge-amiga-hunk-executable-completeness-spec-v0_3.md).

It is originally inspired by [64tass](https://tass64.sourceforge.net) in terms of feature scope and notation style.

## Documentation

Detailed documentation:

- [Code guide and course](documentation/code-guide/README.md): understand the current Rust and native implementation through source maps and short guided lessons
- [opForge Reference Manual](documentation/opForge-reference-manual.md): assembler syntax, directives, expressions, formatter behavior, and CLI semantics
- [AmigaGuide edition](documentation/opForge.guide) for MultiView on AmigaOS
- [libopforge Developer Guide](documentation/libopforge-developer-guide.md): public Rust embedding surface, workspace layering, preview API boundary, and host integration guidance
- [Embedding Cookbook](documentation/libopforge-embedding-cookbook.md): embedding recipes for borrowed, owned, in-memory, and prepared-session hosts
- [Execution Modes and Lockstep Guide](documentation/libopforge-execution-modes-and-lockstep-guide.md): `Rust`, `Vm`, and `Lockstep` execution choices plus parity workflows
- [Diagnostics and Fixits Guide](documentation/libopforge-diagnostics-and-fixits-guide.md): diagnostics, fixits, source maps, and report consumption
- [VM Boundary & Protocol Specification](documentation/vm-boundary-protocol-v1.md): VM host/runtime protocol details
- [Assembler VM Path Guide](documentation/opforge-assembler-vm-path-guide-v0_1.md): contributor-facing walkthrough of the assembler VM path from source file through tokenization, parsing, expression handling, encoding, and artifact emission
- [`examples/`](examples): sample assembler programs and reference fixtures

See the [v1.0.0-beta.1 release notes](RELEASE_NOTES_v1.0.0-beta.1.md) for changes in both editions.
See [embedding](#embedding) for the Rust preview and versioned Desktop C API.

## Installation

For Desktop, extract the archive for your platform. Keep the executable
and `support/compat/mot.i` in the same directory layout. On Windows the
assembler is `opforge.exe`. No compiler is needed to run it.

To build the optimized Desktop edition from source for normal use:

```sh
make release
```

The command-line executable is at `target/release/opforge` (or
`target/release/opforge.exe` on Windows).

To install the command-line executable in Cargo's bin directory instead:

```sh
cargo install --locked --path crates/opforge-cli --bin opforge
```

Cargo builds an optimized release executable for installation, so there is no
need to run `make release` first. Use `make build` for unoptimized debug builds
when developing with or on opForge; see [Development Shortcuts](#development-shortcuts).

For AmigaOS, extract the `opforge-<ref>-amigaos-m68k.lha` release archive
with LhA and double-click **Install-opForge** in the extracted drawer.
Choose a dedicated drawer for opForge, its CPU support files and
`support/compat/mot.i`. If **Selected Drawer** shows only `SYS:`, use
**Make New Drawer...** to create `SYS:opForge`. Check the full destination
before choosing **Proceed**. The installer places the matching runtime
library in `LIBS:`. Keep these files together when upgrading. The
[installed Motorola example](documentation/motorola-source-migration.md#amigaos-follow-up)
uses `-M` to select the installed module directory.
Open `documentation/opForge.guide` in MultiView to browse the reference
manual by directive, CLI option or CPU family.

## Quick Start

Start in an empty project directory. Save the following four lines as
`hello.asm` in plain text.

```asm
    .cpu 6502
    .org $1000
    lda #$2a
    rts
```

For a second example, save this as `entry.asm` in the same directory.
The `.use` line explicitly imports four statements from the installed
`mot.i`. The `-M` option points to its directory. Leave `mot.i` in the package.

```asm
.syntax mot
.cpu 68020
    .use compat.mot (DC.B, EVEN, DC.W, DC.L)
    DC.B "ab",$a0
    EVEN
    DC.W -1,2
    DC.L $89abcdef
```

Run the pair for your system. These commands skip environment defaults.
On Desktop, replace `tools` with the name of the extracted directory beside
your project. On AmigaOS, substitute your installation drawer if needed.

**macOS and Linux**

```sh
../tools/opforge --no-env --bin hello.bin hello.asm
../tools/opforge --no-env entry.asm --bin out.bin -M ../tools/support/compat
```

**Windows PowerShell**

```powershell
..\tools\opforge.exe --no-env --bin hello.bin hello.asm
..\tools\opforge.exe --no-env entry.asm --bin out.bin -M ..\tools\support\compat
```

**AmigaOS Shell**

```text
SYS:opForge/opforge --no-env -i hello.asm --bin hello.bin
SYS:opForge/opforge --no-env entry.asm --bin out.bin -M "SYS:opForge/support/compat"
```

`hello.bin` contains `A9 2A 60`. The Motorola example writes
`61 62 A0 00 FF FF 00 02 89 AB CD EF` to `out.bin`. The fourth byte pads
the data to an even address. See the [migration guide](documentation/motorola-source-migration.md#amigaos-follow-up)
for details.

### Build and examples from a source checkout

The following commands require the source tree. Run them at its root.
Use Rust and Cargo to build locally. The audit check also needs
`cargo-audit` (`cargo install cargo-audit`).

```sh
make build
cargo install --path crates/opforge-cli --bin opforge
```

Assemble a single source file to listing + hex output:

```sh
opforge -l -x -i examples/helloworld.asm
```

Generate binary output from the emitted address range:

```sh
opforge -b -i examples/helloworld.asm
```

Generate Motorola S-record output:

```sh
opforge -s -i examples/helloworld.asm
```

Generate AmigaOS Hunk executable output for a flat 68000 source:

```sh
opforge --cpu 68000 --hunk helloworld.hunk examples/motorola68000/amigaos/helloworld.asm
```

Format a source file in place:

```sh
opforge --fmt -i examples/helloworld.asm
```

The full CLI surface, output-routing rules, directive semantics, and formatter configuration are documented in the [reference manual](documentation/opForge-reference-manual.md) and `opforge --help`.

To inspect the currently registered CPU and capability surface directly, use
`opforge --print-cpusupport` or `opforge --print-capabilities`.

## Embedding

For C and C++, build the shared library with `make build-ffi-release` and use
the matching `opforge.h`. The [desktop v1 guide](documentation/libopforge-c-api.md)
covers linking, the optional static archive, and the feature checklist.
The [complete C example](crates/opforge-ffi/examples/embed.c) returns a
68k Hunk object directly in memory.

The Rust facade remains a preview. Pin a tested revision and use the
versioned C header and library from a matching package.

Embedding documentation:

- [libopforge Developer Guide](documentation/libopforge-developer-guide.md): current Rust embedding surface, workspace layering, and preview API boundaries
- [Embedding Cookbook](documentation/libopforge-embedding-cookbook.md): builder/session setup, in-memory hosts, prepared sessions, and FFI-oriented recipes
- [Execution Modes and Lockstep Guide](documentation/libopforge-execution-modes-and-lockstep-guide.md): runtime-mode selection and parity workflows
- [Diagnostics and Fixits Guide](documentation/libopforge-diagnostics-and-fixits-guide.md): diagnostics, fixits, and source-map handling
- [`crates/opforge-ffi/opforge.h`](crates/opforge-ffi/opforge.h): C-facing ABI contract

## Repository Map

The following paths describe a source checkout.

- [`crates/opforge-lib`](crates/opforge-lib): published `libopforge` facade crate
- [`crates/opforge-core`](crates/opforge-core): generic language semantics (`opcore`)
- [`crates/opforge-asm`](crates/opforge-asm): assembler parsing, encoding, listings, and reports
- [`crates/opforge-engine`](crates/opforge-engine): orchestration, source loading, output routing, and runtime bootstrap
- [`crates/opforge-vm`](crates/opforge-vm): VM/runtime/package support
- [`crates/opforge-cli`](crates/opforge-cli): command-line frontend
- [`crates/opforge-ffi`](crates/opforge-ffi): C-facing ABI layer
- [`native`](native): native deliverables, including the promoted 68020 AmigaOS
  assembler at `native/motorola68000/amigaos/main.asm`. The native frontend,
  package-backed VM, CLI, output, platform and debug code live under
  `native/motorola68000/amigaos/`. The root entry defaults to `.cpu 68020`, uses
  an external-only package catalog, and writes the Hunk executable to
  `build/opforge`. The package builder places `opforge` beside `cpu-support/`
  and builds the matching `libs/opforge.library` for installation in `LIBS:`.
  The CPU tree contains `common.opn` and one `<cpu>.opn` per CPU in each family
  directory. Build a matched executable and package tree with the
  [`build_native_packages` example](crates/opforge-asm/examples/build_native_packages.rs).
  Pass `--standalone` for a self-contained executable or `--embed m68020`
  to embed the m68020 package. Follow native language and
  CPU-family parity in the [completion status](documentation/plans/native-runtime-reset.md) and
  [native build and run guide](native/README.md). Current structural changes and
  their separate runtime/memory qualification are recorded in the
  [native simplification status](documentation/plans/native-structural-evolution.md).

## Development Shortcuts

Run these commands from a source checkout.

For development and debugging, `make build` runs Clippy and builds the
unoptimized debug artifacts. Use `make release` when you need an optimized
build, for example when measuring performance.

Common local commands:

```sh
make build
make test
make reference-test
make test-external-oracle
make build-ffi-release
make build-ffi-static
make test-ffi-packaging
make build-amigaos-package
```

The [AmigaOS package build](native/README.md#build-the-workbench-installer)
writes a verified Workbench installer archive and SHA-256 checksum to `dist/`.

Additional build and test lanes are listed in [`Makefile`](Makefile).
The external-oracle lane expects a local `vasm` installation plus the
`opforge-vasm68k` wrapper described in
[`documentation/opForge-vasm-contributor-install-guide.md`](documentation/opForge-vasm-contributor-install-guide.md).

## Contributor workflow

See the [documentation index](documentation/README.md) and
[workflow guide](documentation/workflow/README.md).
