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

## Feature-parity checklist

The baseline is the public [Rust facade](../crates/opforge-lib/src/lib.rs)
and C header/implementation at `e1f6947c`. **Full** means the listed host
operation is available. **Partial** identifies the subset or restriction.
**Rust only** marks a deliberate boundary. The ABI exposes data and operations,
while Rust retains ownership of assembler semantics.

| Host operation | Baseline C | Desktop C v1 |
|---|---|---|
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
