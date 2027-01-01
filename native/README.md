# Native opForge

This tree contains opForge deliverables assembled by opForge and run on supported
targets. The AmigaOS 68020 assembler is the maintained native product. Its entry
is [`motorola68000/amigaos/main.asm`](motorola68000/amigaos/main.asm); the entry
selects `.cpu 68020`, includes the maintained external-only package catalog, and
declares the Hunk output `build/opforge`.

Native uses reusable [AmigaOS source modules](motorola68000/amigaos/platform/libraries/README.md)
for the Exec, DOS and timer interfaces. Other 680x0 projects can import the
same modules by adding their directory as a module root.

## Build the Workbench installer

From the repository root, run `make build-amigaos-package`. It builds the
release executable and matching library, checks the CPU files listed in
`manifest.json`, and includes the Workbench installer and icon, README,
license and the reference manual in AmigaGuide, Markdown and PDF.
It extracts the LHA into a fresh
directory and compares every file with the staged drawer before writing
`dist/opforge-local-amigaos-m68k.lha` and `dist/SHA256SUMS-amigaos-m68k.txt`.

The target needs Rust, Cargo, Python 3.11 or newer, `bsdtar`, `diff` and the pinned native
LHa for UNIX writer. Follow the [native writer installation recipe](../documentation/native-lha-packaging.md)
for local and hosted builds. Packaging verifies the writer version and fails
if it is missing or unsupported; there is no Java fallback.

To label a test archive, use
`make build-amigaos-package AMIGAOS_REF=test AMIGAOS_DIST=dist/test`.
Use an empty directory for each named build. On the Mac, verify the pair
with `(cd dist/test && shasum -a 256 -c SHA256SUMS-amigaos-m68k.txt)`.

## Build the native files directly

Build the executable and package assets with the maintained package builder. Use
a fresh absolute output directory whose parent already exists:

```sh
cargo run -p asm --example build_native_packages -- \
  --out-dir /tmp/opforge-native-build-20261023
```

The builder retains the assembly output at `build/opforge` and copies the
deployable executable to `opforge` at the top of that directory, beside
`cpu-support/`. It builds the runtime engine at `libs/opforge.library`.
Keep `cpu-support/` beside `opforge` on AmigaOS and install the matching
library in `LIBS:`, for example with `Copy libs/opforge.library LIBS:` from
the transferred build directory. Pass `--standalone` to the builder for a
self-contained executable.

## Install on AmigaOS

Local builds and the GitHub Release Binaries workflow both produce
`opforge-<ref>-amigaos-m68k.lha`.
On filesystems limited to 30 characters, shorten the downloaded filename
to `opforge.lha` after verification. The inner drawer already fits.
Extract it with `LhA x opforge-<ref>-amigaos-m68k.lha` using the actual archive
filename. Open the extracted drawer in Workbench and double-click
**Install-opForge**. Choose a dedicated destination for `opforge`, its
`cpu-support/` tree, `support/compat/mot.i` and the reference guides.
Installer 47.19 can show `SYS:` when `SYS:opForge` does not yet exist.
Use **Make New Drawer...** to create `SYS:opForge` and check **Selected
Drawer** before choosing **Proceed**. The installer copies the matching
`opforge.library` into `LIBS:`. To start from the Amiga Shell, change to
the extracted drawer and run:

```text
SYS:System/Installer Install-opForge APPNAME opForge MINUSER AVERAGE
```

If your Installer is stored elsewhere, use its path from the Shell or set
the icon's Default Tool to that path.
The [verification workflow](../.github/workflows/release-binaries.yml) stores
the archive and its SHA-256 checksum together under the run's Actions artifacts.

## Read the reference manual

In the installed `documentation` drawer, double-click **opForge.guide**.
The book icon uses `SYS:Utilities/MultiView`. From the install drawer you
can also run `MultiView documentation/opForge.guide`. Use the start page
for direct links to installation, CLI options and directives. The Index
button opens the alphabetical lookup. Repository paths and web addresses
are shown as text so the manual works offline.

The [AmigaGuide edition](../documentation/opForge.guide) is checked in.
After editing the [Markdown manual](../documentation/opForge-reference-manual.md),
run `make manual-guide` with Pandoc installed and commit both files.
`make check-manual-guide` checks the source digest without Pandoc and runs
before packaging.

## CPU support

Each `cpu-support/<family>/` directory contains `common.opn`
and one `<cpu>.opn` file per canonical CPU. The `.opn` extension identifies
native CPU support packages. Portable VM packages use `.opasm`, and raw
binary files use `.bin`. Ship the root beside the executable or select another
root with `-P DIR`.
The loader selects the initial target using `--cpu` and the source preamble,
then follows each executed `.cpu`. Add `--embed m68020` to give the compiled-in
68020 target precedence over its external files. The checked-in
`packages/catalog.i` contains catalog metadata only. Directly assembling
`main.asm` uses that external-only catalog and requires the common and CPU
files for each target it loads.

Select RV32IM with `--cpu rv32i` or `.cpu rv32i`. The native package
builder installs `cpu-support/riscv32/common.opn` and
`cpu-support/riscv32/rv32i.opn` in the same tree as the other families.
Rebuild the loader and package tree together to install the new target.

Host package generation shares the Rust hierarchy/runtime model.
[`native_runtime_package.rs`](../crates/opforge-asm/src/native_runtime_package.rs)
lowers a selected target into the BS55 capsule consumed by the native assembler.
[`native_package_build.rs`](../crates/opforge-asm/src/native_package_build.rs)
emits a BFA2 file for each CPU with its dialect index and compact BS55
capsules. A BCM1 `common.opn` contains the dictionary entries used by every
CPU in the family. The loader reads only reached targets and validates each
capsule against the common dictionary. Reached CPUs share that dictionary
during preparation. Layout retains only each reached target's execution
prefix. Package generation runs on the Rust host.
BS55 shares [candidate details and operand records](../documentation/architecture/native-package-candidates.md)
inside each target. This affects every CPU family, including builds that embed
targets. Run the builder above into a fresh directory. Deploy the rebuilt
`opforge`, `libs/opforge.library` and the generated `cpu-support/` tree together.
Replace explicit runtime capsules too. Earlier capsules fail validation.
The standalone build needs no runtime library.

Sequential `.cpu` directives use packages generated in the same catalog build.
The native assembler resolves each reached target from that catalog and keeps
the selected CPU active for following source, including after an include or macro
returns. An inactive branch leaves the active CPU alone.

Normal native builds use one module object directory, `build/ofm`, or the path
selected by `--incremental-dir`. The linker reads the same `.ofm` files used for
incremental reuse. Unchanged modules leave their object files untouched; stale
modules replace their existing files after recompilation. A companion `.ofi`
records timestamps and publication metadata, and is published after the complete
object. Disposable `.bcp` files beside it cache unbound configuration records;
configuration and include lookup are replayed against current inputs, and full
bodies are acquired on object misses. A preparation-cache error falls back to
source. Builds no longer accumulate `objects-1`, `objects-2`, etc. Capture and
preparation scratch is separate from this persistent directory, and defaults to
`build/scratch`. Both directories are relative to the current working directory
and are created when needed. `--capture-dir DIR` overrides temporary storage.

From an exported bundle's directory, `opforge src` builds `src/main.asm` using
its `.cpu` and `.output` declarations. `opforge src/main.asm` also works. The
root file's directory supplies the default module and include search root;
explicit `-M`/`-I` paths add search locations. Product debug includes are relative
to their containing files, so no separate `-I src/debug` is required. Ordinary
CLI builds use the bounded module pipeline and reuse `build/ofm` automatically.

The Shell accepts one input. A direct file defaults to `.asm` or `.s`.
A drawer needs exactly one top-level `main.*` with an assembly or include
suffix (also `.inc` or `.i`). Repeat `--input-asm-ext` or `--input-inc-ext`
to replace the corresponding list. Each 512-byte list holds unique,
case-insensitive extensions as NUL-terminated strings with one trailing
NUL. These options leave module discovery and textual includes unchanged.

The product covers a substantial shared assembler and package-backed runtime
surface. Earlier focused Rust parity and full-source self-host evidence are
recorded in the linked plans for their identified source snapshots. Promotion
does not establish complete Rust language, CPU-family,
or output parity. In particular, full opcore and CPU-family parity and the 2 MiB
memory target remain open. The live parity contract is
[documented here](../agents/rules/native-rust-parity-porting.md); current
completion status and qualified limits are in the
[native assembler plan](../documentation/plans/native-runtime-reset.md).

## Source layout

- `motorola68000/amigaos/main.asm`: native product composition root.
- `motorola68000/amigaos/cli/`: command-line parsing, input selection, target
  selection and progress reporting.
- `motorola68000/amigaos/assembler/`: source acquisition, preparation, symbols,
  values, language processing, modules, layout and output.
- `motorola68000/amigaos/vm/`: tokenizer, parser, expression, encoding and value
  virtual machines.
- `motorola68000/amigaos/packages/`: maintained CPU/package catalog and package
  loading and validation.
- `motorola68000/amigaos/platform/`: operating-system and memory services.
- `motorola68000/amigaos/debug/`: bounded diagnostics, assertions and profiling.
- `motorola68000/amigaos/tests/`: test entrypoints and harnesses, not product
  executables.

Module names use the `opforge.*` namespace. Short local aliases are used at
composition boundaries. Module semantic exports are owned by
`assembler/modules/semantic_exports.asm`; the assembler-facing interface is
`assembler/modules/assembly_interface.asm`.

## Static Hunk services

Build the archive and the archive-linked Native executable from the repository
root:

```sh
cargo run -p cli --bin opforge -- native/motorola68000/libraries/hunk.asm \
  -M native/motorola68000/amigaos -I native/motorola68000/amigaos \
  -D OPFORGE_BUILD_HUNK_LIBRARY
cargo run -p cli --bin opforge -- native/motorola68000/amigaos \
  -I build -D OPFORGE_LINK_HUNK_SERVICES
```

The first command writes `build/opforge-hunk.lib`. Its independently selectable
members contain the reader, linker, validator, stream writer, and their support
routines and data. The second command writes `build/opforge`. The service
modules retain their frame definitions and import the archive's routines through
`.linklib`. The executable entry installs the archive reader addresses at startup
so the frontend can still use compiled module objects. Omit
`OPFORGE_LINK_HUNK_SERVICES` for a source-only bootstrap.

The archive is a build input. The executable loads with its selected Hunk
members already linked. To rebuild the linked configuration on AmigaOS, put
`opforge-hunk.lib` in the exported bundle's `src` directory and run
`opforge src -D OPFORGE_LINK_HUNK_SERVICES`. Set
`OPFORGE_COMPACT_EXPORT_HUNK_SERVICES_ARCHIVE` to the archive's path when running
the compact self-host export to package and qualify that configuration.

The `opforge.hunk` entry points use those modules' existing register and frame
interfaces.

| Entry points | Frame and ownership |
| --- | --- |
| `readArchive`, `releaseArchive` | The caller keeps archive bytes alive until release. The archive frame owns the decoded tables. |
| `linkImage`, `releaseLink` | The link frame borrows the source image, reference array, and archives, and owns the linked image's backing storage. |
| `validateImage` | The caller owns the image frame, its parts, and their payloads and fixups. |
| `beginStream`, `nextChunk` | The caller supplies an image, frame, and metadata buffer. Consume each returned chunk before requesting the next. |

The
[stream caller](../crates/opforge-asm/tests/fixtures/native_hunk_archive_caller.asm)
shows how to import just the required entry points with `.linklib`.
Native can build the same archive with the arguments above. It replays module
source when the archive needs symbol rows from its dependencies. Callers can
link against the archive from either assembler.

## Static flat output

Build the archive and standalone caller from the repository root.

```sh
cargo run -p cli --bin opforge -- native/motorola68000/libraries/flat.asm \
  -M native/motorola68000/amigaos -I native/motorola68000/amigaos \
  -D OPFORGE_BUILD_FLAT_LIBRARY
cargo run -p cli --bin opforge -- crates/opforge-asm/tests/fixtures/native_flat_archive_caller.asm \
  -M native/motorola68000/amigaos -I native/motorola68000/amigaos -I .
```

The first command writes `build/opforge-flat.lib`. Import
`opforge.flat.beginStream` and `opforge.flat.nextChunk` with `.linklib`. The
[standalone caller](../crates/opforge-asm/tests/fixtures/native_flat_archive_caller.asm)
uses an explicit BIN range and streams the initialized bytes and padding to a
file. The archive writes the flat payload. Callers can supply a container
prefix, as the CLI does for PRG.

BIN and Hunk use the same
[stream ABI](motorola68000/amigaos/assembler/output/stream_provider.asm).
Pass the caller-owned frame in `A0` to `beginStream`, then pass that same frame
to each `nextChunk`. On `ITEM`, `A0` points to borrowed bytes and `D1` gives
their count. Consume or copy them before requesting the next chunk. The format
defines its input records and frame layout. BIN uses sorted spans over an
immutable payload. Hunk uses segment and relocation records. Both can stream
through the same generator and context fields in the file transport.

Place the archive beside the Native source tree's `main.asm`, as with the
Hunk services archive, then select it when assembling the Native CLI.

```sh
cp build/opforge-flat.lib native/motorola68000/amigaos/
cargo run -p cli --bin opforge -- native/motorola68000/amigaos \
  -D OPFORGE_LINK_FLAT_OUTPUT
```

This embeds the selected flat archive member in `build/opforge`. On AmigaOS,
put `opforge-flat.lib` in `src` and self-build with
`opforge src -D OPFORGE_LINK_FLAT_OUTPUT`.

## Native assembly API

A Native program can call the same assembler engine as the Shell command.
Import `opforge.assembler.api` for the request, result and observer declarations
and call `opforge.assembler.driver.assemble` with the two records in `A0` and
`A1`. Both records are caller-owned, word-aligned and separate. Zero the
request before setting fields. The call preserves all registers except `D0`,
which mirrors `Result.Status`. The condition codes reflect that status.

For a file build, set `Mode=MODE_DISCOVERY`, `SourcePath`, and the target
catalog, CPU and package root. For an explicit runtime package,
leave `Cpu` zero and set `PackagePath`. Use `OUTPUT_SOURCE` to take the output requests
from source metadata, or set an output kind and path. The current API reads
and writes AmigaDOS files. Request strings, catalog bytes and optional
observer context stay valid until the call returns.

The result contains a status, a failure category and the source ordinal and
line when available. It also reports module reuse and rebuild counts from the
final attempt. Optional synchronous progress and diagnostic callbacks can
copy the events or bytes they need. The Shell adapter implements those callbacks
for its usual progress display and messages. The engine allows one active
invocation per loaded instance. Attempts to enter it concurrently or from an
observer return `BUSY`. The caller may use the same request and result records
again after return.

### Static libopforge

Build `libopforge.lib` and the standalone caller from the repository root.

```sh
cargo run -p cli --bin opforge -- native/motorola68000/libraries/opforge.asm \
  -M native/motorola68000/amigaos -D OPFORGE_BUILD_LIBOPFORGE
cargo run -p cli --bin opforge -- crates/opforge-asm/tests/fixtures/native_assemble_caller.asm \
  -M native/motorola68000/amigaos -I native/motorola68000/amigaos -I build
```

The archive is written to `build/libopforge.lib`. Import the request definitions
from `opforge.assembler.api` and bind the archive entry point with
`.linklib "libopforge.lib", assemble=opforge.assemble`. The library uses the
same register and state contract described above. Keep the target catalog and
CPU support packages available to the calling program.

The archive contains one member with an API section, two engine code sections,
data, and BSS. `exports=first` exposes the API section and keeps the remaining
sections available to its internal relocations. The
[standalone caller](../crates/opforge-asm/tests/fixtures/native_assemble_caller.asm)
shows initialization, callback use, failure handling and sequential calls.

The Rust CLI can build the archive-linked Native CLI from the repository root
in one command.

```sh
cargo run -p cli --bin opforge -- native/motorola68000/amigaos \
  -M native/motorola68000/amigaos -I native/motorola68000/amigaos \
  -I build -I native/motorola68000/libraries \
  -D OPFORGE_LINK_LIBOPFORGE -D OPFORGE_BUILD_LIBOPFORGE
```

The CLI's `.linklib` declaration uses `opforge.asm` to build
`build/libopforge.lib` when the archive is missing. It then writes
`build/opforge` with the engine and Hunk services linked into the executable.
For the same one-command build on AmigaOS, stage the library's
`native/motorola68000/libraries/opforge.asm` as `src/opforge.asm` beside
the other self-host sources and run

```text
opforge src -I build -D OPFORGE_LINK_LIBOPFORGE -D OPFORGE_BUILD_LIBOPFORGE
```

The same command reuses `build/libopforge.lib` on subsequent builds. The first
archive section holds the API and belongs to the archive's root module, so
Native emits its exact symbol index from that module and links the engine
from separately compiled objects. With the default disk capture directory,
the archive producer's completed objects are in `build/scratch/objects`.
The CLI's incremental objects and validity markers are in `build/ofm`.

Set `OPFORGE_COMPACT_EXPORT_LIBOPFORGE_ARCHIVE` to the archive path to package
and qualify this configuration with the compact self-host exporter.

### Runtime opforge.library

Build the AmigaOS runtime library from the repository root.

```sh
cargo run -p cli --bin opforge -- native/motorola68000/libraries/opforge_library.asm \
  -M native/motorola68000/amigaos -M native/motorola68000/libraries \
  -M support/amigaos -I native/motorola68000/amigaos -I support/amigaos
```

This writes `opforge.library` for a 68020 or later. The source's `prepare=`
hook generates the Resident section and Exec lifecycle vectors. Install the
file in `LIBS:` or pass its full path to `OpenLibrary`. The library's initial
version is 1.0.

To link the flat archive into the runtime engine, stage `opforge-flat.lib`
beside the Native source tree's `main.asm`. Add `-D OPFORGE_LINK_FLAT_OUTPUT` to the
`opforge_library.asm` build above. Build its Shell executable with
`-D OPFORGE_LINK_OPFORGE_LIBRARY` as shown below. The archive is a build
input for `opforge.library`.

Import `opforge.library.interface` for `VERSION` and `ASSEMBLE`. Open the library
with `VERSION` as the minimum version, put the returned base in `A6`, and call
`jsr library.ASSEMBLE(a6)` with the request in `A0` and result in `A1`.
`ASSEMBLE` is the first custom vector at `-30`. The same request, result, callback,
catalog, and CPU package contract applies. All opens share one engine instance.
An overlapping call returns `BUSY`. Close the base with `CloseLibrary` when
the caller is finished.

The [Shell caller](../crates/opforge-asm/tests/fixtures/native_assemble_caller.asm)
selects the runtime library with `-D OPFORGE_USE_DYNAMIC_LIBRARY`. The parity
test builds both callers, loads `Work:opforge.library` through Exec, and compares
their Hunk and BIN files with a live Rust assembly of the same input.

#### Runtime-linked Native CLI

The package builder selects the runtime engine by default. When assembling
the Native CLI directly, select the same configuration with this command.

```sh
cargo run -p cli --bin opforge -- native/motorola68000/amigaos \
  -D OPFORGE_LINK_OPFORGE_LIBRARY
```

The resulting `build/opforge` opens `opforge.library` from the AmigaOS library
search path for each assembly command. Put the library in `LIBS:` and keep the
CPU packages beside the CLI in `cpu-support`, or supply them with `-P`.
Choose one engine selector per build. The runtime selector is incompatible
with `OPFORGE_LINK_LIBOPFORGE` and `OPFORGE_LINK_HUNK_SERVICES`. The package
builder keeps either explicit static selector and builds the corresponding
self-contained executable.

On AmigaOS, run `opforge src -D OPFORGE_LINK_OPFORGE_LIBRARY` to self-build
the runtime-linked CLI. Add `--rebuild` for a cold module-cache run. Help and
version requests work before the library is installed.

## Validation and performance records

The full self-host commands are `opforge src --rebuild` for a cold build and
`opforge src` for an unchanged incremental build. The application's
incremental objects remain in one `build/ofm` set. The earlier `cohort.ofc`
bypass is retired. Current builds perform
current configuration before per-module object admission, using cached unbound
configuration records where valid and acquiring bodies only for misses, then
link and write outputs. An unchanged invocation is therefore still a real build.
The disk registry can keep complete, validated module interfaces from those
objects so imports can resolve from memory. It keeps a bounded set on
small systems and uses spare Fast RAM for more interfaces.
During assembly, Native resolves symbol names through interned component and
path IDs. The name pager stores shared component text and masks for original
case. Spare Fast RAM allows it to retain more of that payload. See
[capture storage](../documentation/plans/native-lazy-preparation.md#storage-policies).

Deleting `build/ofm` clears the persistent module cache; `--rebuild` bypasses reuse.
`--rebuild` also bypasses preparation reuse. The rejected completed-build
freshness shortcut is not part of the product.
[Changed-source measurements](../documentation/plans/native-performance-diagnosis.md#resident-semantic-entries)
record the latest matched release results and separate heap tradeoff; they are
not a cumulative speed series.

[Current qualification](../documentation/plans/native-runtime-reset.md#current-product-state)
identifies the exact source, executable, package and full cold/warm proof.
[Runtime and memory measurements](../documentation/plans/native-performance-diagnosis.md)
separate identical-input comparisons from changed-source self-host qualification.
FS-UAE uses the established 68020/unrestricted-speed, 8 MiB Workbench profile and
64 KiB stack. Those times are not physical A6000 times, and package loading also
consumes process memory. Each hardware bundle states its own validation status.

The A6000 release and self-host bundle includes packages for every supported
native CPU family. Use `--cpu` or a source `.cpu` to assemble for any installed
target. The bundled self-host command selects 68020 through `src/main.asm`.
For manual A6000 testing, upload an exported bundle without starting assembly:

```sh
python3 scripts/performance/run_a6000_incremental.py --bundle DIR --copy-only
```

This discovers the host with `ash -l`, copies to `Development:`, verifies the
transferred files, and prints the on-device directory and commands. It also
copies `run-selfhost` for optional execution on the device. The single-build
runner `run_a6000_selfhost.py` accepts the same option. Copying files does not
establish native completion or output parity.

Native Motorola 68000 assembly formatting is checked with:

```sh
make native-68000-format-check
```

Focused native and emulator checks, including the required fresh-run proof for
completion claims, are described in the
[native parity contract](../agents/rules/native-rust-parity-porting.md) and the
[workflow guide](../documentation/workflow/README.md).
