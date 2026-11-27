# opForge unreleased changes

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
- Build classic AmigaOS runtime `.library` files with `format=hunk` and
  `support/amigaos/exec_library.i`. The include supplies the Resident tag
  and standard lifecycle vectors for libraries loaded by Exec's `OpenLibrary`.

## AmigaOS source modules

- Reuse the Exec, DOS, and timer interfaces used by Native opForge through
  `amigaos.exec`, `amigaos.dos`, and `amigaos.timer`.
- Import `call` and `LIBCALL` from `amigaos.calls` for calls such as
  `.call dos, OUTPUT` and `LIBCALL dos, OUTPUT`. Both load the module's
  exported base into `A6` before calling the vector.
