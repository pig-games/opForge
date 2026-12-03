# opForge v1.0.0-beta.1

This prerelease targets testing and migration, not a finalized stable API.
Rust and Native share source syntax but have distinct command-line options.
For Native deployments, ship the executable and regenerated BS53 `cpu-support/`
tree together; do not mix package generations.

## Reference documentation

- The [reference manual](documentation/opForge-reference-manual.md) separates
  the Rust and Native CLI options and explains the supported Hunk relocation forms.
- The output reference points to complete static archive, integrated link,
  Resident library and Hunk debug workflows.
- Start with the shared language quick starts; see the
  [Native deployment guide](native/README.md) for executable and package builds.

## Assembly language

- Rust and Native accept named arguments for `.macro` and `.segment` calls.
  Write `name=value` in any order after any positional arguments.
- Compile-time strings support `.split`, `.len`, byte indexing, and exact
  equality. `.text` and `.null` accept computed strings.
- Rebuild Native runtime packages for the BS53 capsule format.

## Hunk output and linking

- Rust and Native accept `debug=line` and `debug=full` on source Hunk outputs.
  Use these options for source-line and qualified-symbol breakpoints in PUAE.
- Rust and Native emit indexed Amiga static link libraries with `format=hunklib`,
  qualified public labels, and relocations between the selected sections.
  Use `members=sections` to keep unused sections out of the linked executable
  while following references to private code, data, and BSS.
- The Rust CLI links relocatable Amiga Hunk objects and static libraries
  into an executable with `opforge link`.
- Rust and Native recognize module-level `.linklib` declarations and link external
  static libraries during the same command that assembles the executable.
- Use `.linklib "arith.lib" as arith` or `.linklib "arith.lib"` to call an archive
  export as `arith.answer`. Both forms retain demand-driven member selection.
- Use `prepare=libout.resident(version=1, revision=2, vectors={answer})` with
  `format=hunk` to generate an AmigaOS runtime library's Resident section
  and lifecycle vectors. The generic `prepare=` option runs a source segment
  and prepends its generated section to the output.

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
