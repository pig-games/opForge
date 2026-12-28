# opForge v1.0.0-beta.1

This beta is for testing and migration. The Rust host API remains a preview.
See the [reference manual](documentation/opForge-reference-manual.md) for
the CLI options by edition and the [migration guide](documentation/motorola-source-migration.md)
for worked examples and limitations.

## Installation and compatibility

- Start with the [two installed examples](README.md#quick-start) in an empty
  project directory. Both packages include `support/compat/mot.i`.
- Pin the [Rust preview API](documentation/libopforge-developer-guide.md#compatibility)
  to a tested revision. The [Desktop C API v1](documentation/libopforge-c-api.md)
  provides a versioned, size-checked request and consistent host operations;
  use the header and library from one build and re-test on upgrade.
  [Source paths](documentation/libopforge-diagnostics-and-fixits-guide.md#7-preprocessed-source-navigation)
  can contain host-specific separators.
- Use the AmigaOS executable, `libs/opforge.library` and the full
  `cpu-support/` tree from the same build. The current native capsule is
  BS54. Replace older packages and the library together.
- The Desktop archive contains the assembler, language server, FFI library
  and header. The VS Code client and Python migration tool are available
  separately in the source tree.
- [Release Binaries](.github/workflows/release-binaries.yml) stages four
  archive/checksum pairs under their final versioned names. Publication
  uses the [qualified files](documentation/workflow/beta1-qualification.md#promote-the-qualified-files)
  without rebuilding. Links in the packaged Markdown open shipped files
  locally and point to the matching source commit for checkout-only material.
- Desktop and Native release archives include the reference manual in
  PDF and Markdown under `documentation/`.
- The AmigaOS installer also includes `documentation/opForge.guide`.
  Double-click the book icon to browse the manual and alphabetical index
  in MultiView.
- Native AmigaOS builds ship as an `.lha` archive with a SHA-256 checksum.
  The Workbench installer asks for a destination drawer and installs the
  matching runtime library in `LIBS:`. If only `SYS:` is selected, use
  **Make New Drawer...** to create `SYS:opForge` before proceeding.
  Run `make build-amigaos-package` to
  build and verify the same installer package locally in `dist/`.
  See the [Java-free LHa build instructions](documentation/native-lha-packaging.md).
  The installer includes the matching Motorola compatibility module in
  `support/compat` and the migration guide in `documentation/`. Use the
  installed `support/compat` directory with `-M` for Motorola source.

## Source compatibility

- Windows accepts an absolute drive path for `--bin` with or without an
  address range, including `C:\work\hello.bin` and `C:/work/hello.bin`.
- Windows diagnostics retain surrounding lines for root source paths
  written with backslashes. The displayed filename keeps its original spelling.
- With a Desktop output directory set, `.output`, `.mapfile` and
  `.exportsections` reject Windows paths that would replace the selected
  directory, including `/file.o` and `C:file.o`.
- Both editions default to opForge notation. Select `--syntax mot` for a
  68000-family project. A file's leading `.syntax` overrides the build
  default for that file only. An unmarked include uses the build default.
  `OPFORGE_SYNTAX` supplies a default below the CLI setting. Use `--no-env`
  to ignore opForge configuration variables.
- AmigaOS also reads `OPFORGE_CPU`, comma-separated `OPFORGE_DEFINES`,
  and semicolon-separated `OPFORGE_MODULE_PATHS` and `OPFORGE_INCLUDE_PATHS`.
  Explicit CPU and definition settings win. Environment roots follow local
  lookup and precede `-M` and `-I`. An explicit runtime package supplies
  its own CPU. A bare source filename such as `main.s` now searches the
  current AmigaOS drawer for includes before trying configured roots.
- Both editions accept repeatable `--input-asm-ext` and `--input-inc-ext`
  for entry selection. AmigaOS drawers now count `main.i` and `main.inc`
  alongside `main.s` and `main.asm` by default. Keep exactly one match.
  Direct files use the assembly list. Module discovery is unchanged.
- The optional `--syntax-optimizations vasm-speed` preset selects
  size-changing translations explicitly. Check code layout before adopting
  it. The [editor actions](documentation/motorola-source-migration.md#editor-actions)
  and Python conversion tool support incremental migration.
- [Standalone Hunk objects](documentation/opForge-reference-manual.md#standalone-hunk-objects)
  are available on both editions. `opforge main.s --hunk-object` writes
  `main.o`. An explicit name keeps its exact extension, including no extension.
  Distinct Hunk outputs can share the same implicit CODE selection. Input
  and output path collisions are rejected before writing the object or listing.
  Both editions protect files read by `.incbin`, including a binary input
  whose name matches the default object name.
  Desktop includes diagnostics and fixit reports in the check and protects
  included sources even when preprocessing fails. Hosts matching the
  preview Rust error enum should handle `AsmErrorKind::OutputConflict`.
  For up to 32 named sections on AmigaOS, use a single source
  `.output` with `format=hunk-object` and `sections=` instead.
- Native builds stream large assets and Hunk output, batch writes when
  Fast RAM permits and retain the low-memory path. Recent fixes cover
  alignment replay, forward references and 68080 instruction sizing.

## Assembly language

- A struct declaration's name can supply its size directly in a numeric
  operand, for example `move.l #Frame,d3`. Use `.len(Frame)` for arithmetic
  or a typed alias. Both editions accept 68k displacements such as
  `lea -.len(Frame)(sp),sp`. Field offsets remain absolute when added to
  a relocatable address.
- AmigaOS now reads a local record field when the record shares an import
  alias and the module has no matching export. A matching export takes
  precedence, and a private one still fails.
- Desktop and AmigaOS accept `.align boundary, fill[, offset]` to emit
  padding bytes up to a chosen address remainder. One-operand `.align`
  keeps its gap behaviour. AmigaOS recalculates padding when cached modules
  move and automatically rebuilds older cache entries.
  The Motorola library and migration tools now
  use explicit zero padding for `EVEN` and retain the DevPac guard for
  `CNOP`. Upgrade the tools together because older Desktop builds could
  ignore the extra operands.

- Use `.export` for
  section-relative definitions and `.extern` for absolute 32-bit references
  and checked 68000 `jsr d16(a6)` library vectors.
- AmigaOS accepts `--syntax mot|opforge` and file-local `.syntax` headers.
  With the shared `mot.i` on the module path, the [native adapter](documentation/motorola-source-migration.md#native-subset)
  automatically imports checked data, alignment and file statements on
  68000-family targets. Selected, renamed and wildcard imports now resolve
  dotted statement names across source files. Templates can use
  `.incbin .callerpath("tiles.bin")` on either edition.
- Desktop `--syntax mot` automatically supplies checked `compat.mot`
  statements on 68000-family CPUs, including `XDEF` and `XREF` name lists.
  Standard calls no longer need `.use`. Select size-changing aliases with
  `--syntax-alias` or an explicit import. Quoted includes can fall back to
  one `-I` match. Positional macros work across includes in the same module
  and profile, with limited support for `\@`, `IFC` and `IFNC`.
- Desktop and AmigaOS statements, macros and segments support
  [`.unique()`](documentation/opForge-reference-manual.md#invocation-local-identifiers)
  and [`List<ident>`](documentation/opForge-reference-manual.md#iterating-over-names).
  In Desktop Motorola mode, `\@` no longer consumes a positional argument.
- On Desktop and AmigaOS, [`.checked(...)`](documentation/opForge-reference-manual.md#checked-data-fields)
  validates byte, word and long fields before narrowing. Desktop Motorola
  `DC.L` also accepts relocatable addresses and external addends.

- Desktop 68080 `DBcc.L` and `FDBcc.L` now measure from the displacement
  word. Reassemble existing code using these instructions. Desktop also
  accepts postincrement `STORE` and `CLR.L An` on the 68080.
- Desktop `--syntax mot` adds declaration guards, register moves and
  selected literal address and octal forms. `compat.mot` adds explicit
  branch and restore aliases, DevPac field offsets, bits and enums.
  See the [ApolloDemo comparison](documentation/motorola-source-migration.md#apollodemo-field-check)
  for the unchanged four-file assembly build and linked byte comparison.

- Desktop Motorola syntax adds caller-relative `INCBIN`, checked signed and
  symbolic `DC` lists, zero-filled `DS` and omitted `DCB` values. The family
  adapter supports a subset of local labels, assignments, conditionals,
  repetitions, positional macros, SDK includes and explicit sections.
  See the [migration guide](documentation/motorola-source-migration.md#desktop-source-forms).
- VS Code and the language server use `opforgeLsp.outputFormat` and
  `opforgeLsp.syntaxAliases` for validation and statement previews. Selecting
  `hunk-object` lets exports resolve against the implicit CODE section.
- **Expand statement in place** covers all public `mot.i` statements,
  including explicitly selected instruction aliases. Small changes show
  the affected lines. Larger changes open a scrollable VS Code diff.
  **Go to Definition** follows `.extern` uses to exact-case exported labels,
  included absolute definitions or their import declarations.
- Rust hosts can request multiple expansions with `preview_statements`.
  Rust preview consumers now match `StatementExpansion.definition` on
  `StatementDefinition::File` or
  `StatementDefinition::Bundled` in place of reading `definition_file`.
- Preview multiple imported statements in VS Code or use
  `tools/mot_to_opforge.py --expand-statements --verify-binary` to compare
  the two binary images before showing a diff.

- On PC and AmigaOS, `.include .callerpath("file.i")` in a statement, macro
  or segment resolves the file beside the invocation. Plain includes still
  start beside the definition. PC Motorola syntax uses the `compat.mot`
  statement for bare `INCLUDE` with or without an explicit import.

- On PC and AmigaOS, `.warning "message"` reports a nonfatal diagnostic in
  active source, including statement, macro and segment bodies. Both editions
  support `--Werror`. The PC edition also supports `--no-warn` and editor diagnostics.
- Use `List<Instruction>` for captured macro and segment bodies. This replaces
  the experimental `InstructionList` spelling. Both editions also accept
  final `List<byte>`, `List<word>`, `List<long>` and `List<expr>` parameters
  in statements, macros and segments. The bundled PC Motorola compatibility
  module uses them for variable-length `DC.B`, `DC.W` and `DC.L` rows.

- Add assembler support for the five Core 12895 development `MOVE16`
  encodings with unbanked indirect operands. Use `MOVE16.AMMX` for the
  unmasked development form and `MOV16COUNT[.WM]` for the counted forms.
  Hardware behavior still needs qualification.
- Add the November 2026 PRM direct three-operand `FADD`, `FSUB`, `FMUL`,
  `FDIV`, and `FSQRT` encodings to the 68080 CPU package. Existing
  overlapping BANK-prefixed FPU forms keep their encoding. Both assemblers
  convert integer expressions in `.S` and `.D` immediates to IEEE-754.
- Add the November 2026 PRM variable-stride `TEX` load and `REX` store
  using `(An,Ax,Ay*Dm)` on 68080. Add `MOVEH` high-word stores for indirect,
  postincrement, and predecrement operands to the 68080 CPU package.
- Correct `MOVE2` to use the November 2026 PRM encoding. The 68080 package
  supports address-indirect loads and stores with a data-register pair in
  byte, word, and long sizes. Reassemble affected source and regenerate the
  AmigaOS 68080 CPU support package.
- Correct the 68080 AMMX opcodes for `STOREM` (`$05`), `STOREILM` (`$25`),
  and `STOREM3` (`$26`) to match the November 2026 PRM bit tables. Reassemble
  affected source and regenerate the AmigaOS 68080 CPU support package.
- Rust and Native accept named arguments for `.macro` and `.segment` calls.
  Write `name=value` in any order after any positional arguments.
- Compile-time strings support `.split`, `.len`, byte indexing, and exact
  equality. `.text` and `.null` accept computed strings.
- Borrowed AmigaOS DOS helpers accept named operands such as
  `.dos.write file=d4, buffer=a0, length=d6` using the base already in `A6`.

## Hunk output and linking

- Rust and Native accept `debug=line` and `debug=full` on source Hunk outputs.
  Use these options for source-line and qualified-symbol breakpoints in PUAE.
- Rust and Native emit indexed Amiga static link libraries with `format=hunklib`,
  qualified public labels, and relocations between the selected sections.
  Use `members=sections` to keep unused sections out of the linked executable
  while following references to private code, data, and BSS.
- Use `exports=first` with a single Hunk archive member to publish just the
  first section's public addresses. Native `libopforge.lib` uses it to expose
  `opforge.assemble` with the shared request and result records.
- Build the Native CLI with `-D OPFORGE_LINK_LIBOPFORGE` to link its
  assembly engine from `libopforge.lib`.
- The Rust CLI links relocatable Amiga Hunk objects and static libraries
  into an executable with `opforge link`.
- Rust and Native recognize module-level `.linklib` declarations and link external
  static libraries during the same command that assembles the executable.
- Desktop now enforces module visibility on imported `.linklib` calls as it
  does for data. Use `.pub` before the binding to allow another module to
  reference it with either `jsr` or `.long`.
- Use `.linklib "arith.lib" as arith` or `.linklib "arith.lib"` to call an archive
  export as `arith.answer`. Both forms retain demand-driven member selection.
- Add `from "arith.asm"` to `.linklib` to build a missing archive from its
  source module during the application build. Existing archives are reused.
- Native can build a missing `libopforge.lib` during the same command that
  links it into the CLI, including on the 8 MiB self-host profile.
- Build Native opForge against its Hunk services archive with
  `-D OPFORGE_LINK_HUNK_SERVICES`. The build resolves `opforge-hunk.lib`
  through the normal include search path and links its selected members into
  the executable.
- Build `opforge-flat.lib` with `-D OPFORGE_BUILD_FLAT_LIBRARY` to stream raw
  BIN output from a standalone Native caller. BIN and Hunk share the same
  stream calling convention.
- Assemble the Native CLI or `opforge.library` with
  `-D OPFORGE_LINK_FLAT_OUTPUT` to link its flat provider from
  `opforge-flat.lib` beside the Native source tree's `main.asm`.
- Use `prepare=libout.resident(version=1, revision=2, vectors={answer})` with
  `format=hunk` to generate an AmigaOS runtime library's Resident section
  and lifecycle vectors. The generic `prepare=` option runs a source segment
  and prepends its generated section to the output.
- Build `opforge.library` for AmigaOS programs that call the Native assembler
  through Exec's `OpenLibrary`. Its `assemble` vector uses the same request
  and result records as `libopforge.lib`.
- The Native package builder now produces the runtime-linked CLI and
  `libs/opforge.library` by default. Install the matching library in `LIBS:`.
  Pass `--standalone` to build a single self-contained executable. For direct
  assembly of the CLI, select the runtime engine with
  `-D OPFORGE_LINK_OPFORGE_LIBRARY`.

## AmigaOS source modules

- Reuse the Exec, DOS, and timer interfaces used by Native opForge through
  `amigaos.exec`, `amigaos.dos`, and `amigaos.timer`.
- Import `call` from `amigaos.calls` for calls such as `.call dos, OUTPUT`.
  The macro loads the module's exported base into `A6` before calling the vector.
- The Native code and its harnesses use shared AmigaOS declarations. The Exec
  module also provides inline `allocMem` and `freeMem` segments.
- `.exec.openLibrary` accepts optional `lib`, `version`, and `revision`
  arguments. A bare name such as `"dos"` expands to `"dos.library"`.
- Exec, DOS, and timer modules expose function-level helpers with optional
  positional and named operands. Omitted arguments use the ABI registers.
  Pass `base=a6` to reuse the current base register.
