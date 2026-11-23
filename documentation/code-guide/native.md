# Reading the native implementation

Read [the Rust guide](rust.md) first, then use this page to find the native
responsibility that corresponds to a concept you already understand. Native
modules are not a line-for-line translation of Rust APIs. Their register ABIs,
stationary owner descriptors, packed records and borrowed views are part of the
design, rather than incidental assembly syntax.

This is a source-reading map, not a claim of full Rust/native parity. The
maintained product is the AmigaOS executable rooted at
[`main.asm`](../../native/motorola68000/amigaos/main.asm). Its `.cpu 68020`
selects the processor on which the assembler itself runs. The package selected
for a user's assembly selects the processor whose instructions it emits. A
68020 implementation can therefore assemble 6502 source using a 6502 package.

## Start with the composition boundary

`main.start` loads the catalog address into A0 and tail-calls `cli.start`.
The catalog is included at build time; the product declares its own Hunk output.
Read these three files in order:

1. [`main.asm`](../../native/motorola68000/amigaos/main.asm): executable composition.
2. [`cli/entry.asm`](../../native/motorola68000/amigaos/cli/entry.asm): Shell adapter.
3. [`assembler/driver.asm`](../../native/motorola68000/amigaos/assembler/driver.asm): assembly orchestration.

`cli.start` opens DOS, obtains the argument string and calls `args.parse`,
`input.resolve` and `target.select`. It fills `driver.Frame`, closes its DOS
handle and invokes `driver.execute`. Input resolution and initial package
selection belong here; source preparation does not own command-line policy.

`driver.execute` copies request settings, acquires runtime/package resources,
prepares sources, configures artifacts, assembles and writes outputs. Its common
cleanup path retires borrowed publication state before releasing owners.
The public comment specifies A0=`Frame`, D0=Shell status, with D1–D7/A0–A6
preserved. Read each callee's own ABI before following registers across a call.

```mermaid
flowchart TD
    main[main.start + catalog] --> cli[cli.start]
    cli --> driver[driver.execute]
    driver --> prepare[driver.prepare]
    prepare --> package[packages.loader.acquire]
    prepare --> program[source.program.run]
    program --> acquisition[source.acquisition]
    acquisition --> config[configuration frontend + module graph]
    program --> publication[driver.publishSource callback]
    publication --> producer[modules.producer / private compiler]
    publication --> replay[source replay + root frontend]
    driver --> layout[layout.assembly]
    layout --> objects[registry / stored objects]
    driver --> artifacts[output.artifacts.write]
```

The diagram shows responsibilities and major calls, not every branch or exact
execution order inside `prepare`. Package reuse, discovery and reference-module
selection change which preparation route is exercised.

## Module families

All paths in this table are below
[`native/motorola68000/amigaos`](../../native/motorola68000/amigaos).

| Family | Question it answers | First file to read |
|---|---|---|
| `cli` | What did the Shell request? | [`entry.asm`](../../native/motorola68000/amigaos/cli/entry.asm) |
| `packages` | Which validated target programs and tables are available? | [`loader.asm`](../../native/motorola68000/amigaos/packages/loader.asm) |
| `assembler/source` | Which physical inputs and captured lines exist? | [`acquisition.asm`](../../native/motorola68000/amigaos/assembler/source/acquisition.asm) |
| `assembler/prepare` | How do lines become bound numeric records? | [`frontend.asm`](../../native/motorola68000/amigaos/assembler/prepare/frontend.asm) |
| `assembler/language` | How do statements, macros and repetitions execute? | [`statement_execution.asm`](../../native/motorola68000/amigaos/assembler/language/statement_execution.asm) |
| `assembler/symbols` | Which identity, scope and binding does a name denote? | [`scopes.asm`](../../native/motorola68000/amigaos/assembler/symbols/scopes.asm) |
| `assembler/values` | Who owns typed values and their arenas? | [`values.asm`](../../native/motorola68000/amigaos/assembler/values/values.asm) |
| `assembler/modules` | How are dependencies compiled, published and reused? | [`producer.asm`](../../native/motorola68000/amigaos/assembler/modules/producer.asm) |
| `assembler/layout` | Where do selected blocks go, and what bytes result? | [`assembly.asm`](../../native/motorola68000/amigaos/assembler/layout/assembly.asm) |
| `assembler/output` | Which artifacts are requested and written? | [`artifacts.asm`](../../native/motorola68000/amigaos/assembler/output/artifacts.asm) |
| `vm` | How are package-owned programs executed? | VM table below |
| `platform` | How are memory, files and scratch backing managed? | [`paged_store.asm`](../../native/motorola68000/amigaos/platform/paged_store.asm) |
| `debug` | Which optional observations instrument those owners? | [`README.md`](../../native/motorola68000/amigaos/debug/README.md) |

A `.use opforge.… as alias` imports another source module's public interface.
A `.include "…"` inserts a file into the current source context. In the native
implementation this distinction is visible immediately: `driver.asm` imports
owner modules but includes adapter/private implementation fragments such as
`modules/private.i` and `source/acquisition_adapter.i`. An `.i` file can therefore
contain real routines sharing the including module's state; it is not necessarily
just a constants header. Follow includes when a routine cannot be found in the
main `.asm` file.

These same directives are also features of the user's assembled language.
Do not confuse the native product's own module composition with the code that
implements source `.use` dependency discovery or source `.include` expansion.

## Source discovery, configuration and publication

[`source/program.asm`](../../native/motorola68000/amigaos/assembler/source/program.asm)
is the synchronous source-program coordinator. Its public types separate
`PlanInput`, `Request`, `Work`, `View` and `State`. Begin with `run`, then look at
`plan`, `materialize` and `finish` as needed.

`run` acquires configuration, completes a file's graph indexing, orders available
modules and publishes scheduled work through a callback. Discovery can need
another physical file when the graph reports a missing dependency. Configuration
can also need binding before ordering can continue. This is more informative
than imagining one unconditional “read everything, then compile everything” pass.

The coordinator keeps a configuration frontend distinct from the root frontend.
[`modules/configuration.asm`](../../native/motorola68000/amigaos/assembler/modules/configuration.asm)
and [`configuration_program.asm`](../../native/motorola68000/amigaos/assembler/modules/configuration_program.asm)
transport and interpret configuration roles.
[`graph.asm`](../../native/motorola68000/amigaos/assembler/modules/graph.asm)
owns dependency ordering and module spans. Follow graph calls from `program.run`
to understand when an active source `.use` creates work.

[`source/acquisition.asm`](../../native/motorola68000/amigaos/assembler/source/acquisition.asm)
owns physical acquisition, paths, readers, origins and capture storage. Its
`configure`, `readSelected`, `resultView`, `origin`, `retireCaptures` and `finish`
form a useful first reading route. The included `acquisition_*.i` files implement
selection, scanning, configuration and capture details under that owner.

Source `.include` participates in physical acquisition and origin tracking;
source `.use` participates in module discovery, dependency ordering and imports.
Read [`acquisition_configuration.i`](../../native/motorola68000/amigaos/assembler/source/acquisition_configuration.i)
and [`acquisition_lookup.i`](../../native/motorola68000/amigaos/assembler/source/acquisition_lookup.i)
alongside configuration and graph code to follow their interaction. Include
lookup and module lookup have separate CLI root lists; the root-file directory
supplies the default search root.

`driver.publishSource` receives a `program.View` valid only during the synchronous
callback. It selects origin/name metadata, activates the root frontend and tries
private-module production. If that does not publish the work, it materializes and
replays the source body. Before returning, it retires producer/cache borrows and
the source body. Only then can the coordinator acknowledge and retire graph work.

## Four representations worth keeping separate

| Representation | Owner/source | What remains meaningful |
|---|---|---|
| Physical source | acquisition and line readers | File bytes, path and origin; temporary line buffers |
| Unbound capture | [`capture.asm`](../../native/motorola68000/amigaos/assembler/source/capture.asm), [`captures.asm`](../../native/motorola68000/amigaos/assembler/source/captures.asm) | Owned TKVM lines, opaque spelling, whole-line recipes and relative offsets |
| Prepared records | [`records.asm`](../../native/motorola68000/amigaos/assembler/source/records.asm), frontend | Bound numeric source records, flags and typed plan trailers |
| Module object/interface | [`image.asm`](../../native/motorola68000/amigaos/assembler/modules/image.asm), assembly interface | Immutable relocatable fragments, exports/imports and linker metadata |

Captures retain what is needed to replay a line under the appropriate semantic
context. They are not final bound records. `capture.Region` identifies a logical
span and its physical origins. The capture layout is an internal replay contract,
distinct from the persistent module object/interface format.

Prepared records are consumed by assembly without a source-text parser interface.
They still carry provenance and execution/layout information. “No source text in
packed records” does not mean all source can be dropped immediately: macros,
configuration and replay have their own capture lifetimes.

The frontend's `scratchSize`, `begin`, `captureLine`, `replayLine`, `complete*`,
`indexBlocks`, `selectBlocks`, `activate` and `finish` show the lifecycle.
Its scratch is caller-owned and bounded. Read these entry points before exploring
the many statement-specific helpers inside the file.

## Private modules, interfaces and incremental reuse

[`producer.asm`](../../native/motorola68000/amigaos/assembler/modules/producer.asm)
is the boundary around a configured private compilation attempt. `Session`
borrows the root frontend, interface/registry owners and persistence callbacks.
`Attempt` owns its compiler context, replay, declarations and immutable image.
`begin` configures a session; `compile`, `hydrate`, `publish` and `release`
describe the attempt lifecycle.

The request copies its name, span and seed choice. Dependency row/name borrows
remain live through compilation. Independently owned attempts do not imply
concurrent compilation: the compiler and interface session execute one private
frontend at a time. The root frontend descriptor is not swapped into another
owner's place.

[`compiler.asm`](../../native/motorola68000/amigaos/assembler/modules/compiler.asm)
implements the restricted real-source producer for independently relocatable
leaf blocks. Its `Context` and `compile` are a smaller entry surface than the
whole driver. Its imports show the actual collaboration: preparation, assembly,
expression evaluation, exports, layout, admission and publication.

[`interfaces.asm`](../../native/motorola68000/amigaos/assembler/modules/interfaces.asm)
bridges stored dependency values/templates to root and private consumers.
Its `Session` contains separate root/private provider states and borrows the
registry. Follow `beginRoot`, `beginAttempt`, `prepareAttempt`, `seal`,
`releaseAttempt` and `releaseSession`.

[`provider.asm`](../../native/motorola68000/amigaos/assembler/modules/provider.asm)
implements active consumer bindings over immutable stored interfaces. `lookup`,
`acquire` and `resolve` are useful points for tracing a dependency value into
an active frontend. This is a binding service, not the owner of the original
physical source.

[`semantic_exports.asm`](../../native/motorola68000/amigaos/assembler/modules/semantic_exports.asm)
owns semantic export construction; [`assembly_interface.asm`](../../native/motorola68000/amigaos/assembler/modules/assembly_interface.asm)
serializes the final OFMI tail. Its `build` borrows finalized rows, names and
compact arenas only until return; the output is disjoint and failed output
must remain unpublished. Serialized offsets are not live RAM pointers.

[`incremental.asm`](../../native/motorola68000/amigaos/assembler/modules/incremental.asm)
and its included fragments own current cache decisions. A completed `.ofm` is
the object used for both linking and reuse. Its `.ofi` companion holds timestamps,
publication metadata and an optional configuration program. Early configuration
replay and current input validation precede final object admission; object misses
acquire full bodies. `earlyConfiguration` returns a borrowed view that must be
retired with `releaseConfiguration`. These are distinct from final `.ofm` reuse.
Read `incremental_read.i`, `incremental_sources.i`, `incremental_objects.i` and
`incremental_commit.i` to separate admission from publication.

For disk-backed module discovery, `source/program_schedule.i` can retain the
sealed publication order, names, dependencies and physical origin table in
`schedule.ofs`. Recording requires one explicitly named module per selected
file, literal first-winner configuration includes and no parameter or map
seeding. The incremental owner checks the invocation identity, candidate paths
and stamps, and acquired sources and include access. The planner reads the entry
live and reconciles its binding and origins before publication. An input change
or invalid plan returns to ordinary discovery, which can still reuse each
module’s configuration. Each scheduled module goes through ordinary object
admission and can still require body acquisition.

## Ownership in assembly is explicit

[`memory.Block`](../../native/motorola68000/amigaos/platform/memory.asm)
is a descriptor containing `Pointer`, `Capacity` and `Used`. `reserve` may move
the allocation; failure preserves old storage. `release` ends ownership.
Copying this descriptor is not automatically a transfer: inspect the callee's
contract and the clearing of the old descriptor. Registry `add`, for example,
consumes the image descriptor on success and leaves ownership with the caller
on failure.

[`paged_store.asm`](../../native/motorola68000/amigaos/platform/paged_store.asm)
provides dense logical bytes with optional scratch backing, leases and retirement.
A directory row may move during append, so callers retain numeric handles rather
than row pointers. Resident chunks remain stationary while pinned. Logical used
length includes tombstones; payload capacity excludes fully retired rows.

`acquire`/`acquireBlock` create a view; `commitView` and `releaseView` manage its
lease. `retire` and `cleanup` serve different purposes. The resident payload
budget excludes directory metadata, so it is not a total-process-memory figure.
Read [`record_view.asm`](../../native/motorola68000/amigaos/assembler/source/record_view.asm)
for the prepared-record consumer side of this rule.

The registry separates immutable images from mutable placement/address bindings.
In disk mode it retains validated offset-only linker metadata and uses an image
cache for emission; completed objects survive registry release. A metadata
borrow is not permission to retain a payload pointer after the image changes.

[`lexical_store.asm`](../../native/motorola68000/amigaos/assembler/symbols/lexical_store.asm)
separates an eight-byte resident lookup bridge (`Hash.word`, `Next.word`,
`Name.long`) from spelling bytes and semantic rows. `State.Names` is scratch-backed
with a 65,536-byte spelling payload budget. `State.Entries` keeps RAM chunks;
[`binding_records.Entry`](../../native/motorola68000/amigaos/assembler/symbols/binding_records.asm)
is a 36-byte semantic row. The name budget is not a budget for those rows.
`readEntry` copies a row into caller storage; `writeEntry` commits copied bytes
before releasing its mutable view. Bridge bucket links and semantic `Entry.Next`
serve different chains. This is a concrete example of why an ID, name offset,
copied semantic row and acquired spelling pointer must not be interchanged.

## Package programs and native VM executors

Source features such as native `.module`, `.macro`, `.ifdef` and `.include` are
processed while building the executable. They do not themselves describe a
runtime VM. The built executable runs package-owned programs against user input.

The following selected executors show the main runtime responsibilities.

| Executor | Role | Reading entry |
|---|---|---|
| TKVM | Tokenizes source using package tokenizer bytecode | [`tkvm/runtime.asm`](../../native/motorola68000/amigaos/vm/tkvm/runtime.asm) |
| PRVM | Parser programs and statement/macro request execution | [`prvm/runtime.asm`](../../native/motorola68000/amigaos/vm/prvm/runtime.asm), [`macro_runtime.asm`](../../native/motorola68000/amigaos/vm/prvm/macro_runtime.asm) |
| EXVM | Lowers bound numeric expression tokens | [`exvm/runtime.asm`](../../native/motorola68000/amigaos/vm/exvm/runtime.asm) |
| ExprVM | Evaluates expression bytecode and typed values | [`exprvm/runtime.asm`](../../native/motorola68000/amigaos/vm/exprvm/runtime.asm), [`values_runtime.asm`](../../native/motorola68000/amigaos/vm/exprvm/values_runtime.asm) |
| Encoding VM | Executes canonical encoding programs and records fixup evidence | [`encoding/runtime.asm`](../../native/motorola68000/amigaos/vm/encoding/runtime.asm) |
| Value VM | Runs package value normalization/constraint programs | [`value/runtime.asm`](../../native/motorola68000/amigaos/vm/value/runtime.asm) |

ExprVM's `runtime.asm` owns contracts/math/services; `values_runtime.asm` owns the
execution loop. EXVM explicitly consumes bound tokens rather than source text.
These distinctions prevent treating every file named `runtime` as a complete
standalone interpreter.

Host [`native_runtime_package.rs`](../../crates/opforge-asm/src/native_runtime_package.rs)
and [`native_package_build.rs`](../../crates/opforge-asm/src/native_package_build.rs)
generate packages/catalogs from the Rust model. Native package loading validates
the container; native executors run the compiled current contracts. Target CPU
semantics belong in packages and their specialized boundaries, not in generic
source acquisition or output code.

## Layout, output and evidence

[`layout/assembly.asm`](../../native/motorola68000/amigaos/assembler/layout/assembly.asm)
performs bounded sizing and final emission over binary source. Section geometry
converges through source-order sizing passes. Follow its calls into
[`encoding.asm`](../../native/motorola68000/amigaos/assembler/layout/encoding.asm),
[`sections.asm`](../../native/motorola68000/amigaos/assembler/layout/sections.asm)
and the Hunk mapping/reference modules when tracing positions or relocations.

[`output/artifacts.asm`](../../native/motorola68000/amigaos/assembler/output/artifacts.asm)
configures and writes requested outputs. `plan`, `spans`, `records`, `flat` and
Hunk stream/image modules separate policy, emission geometry and formats.
A source-only validation request need not write an output artifact.

Use a narrow probe as a reading companion, not as evidence of the entire product:

- [`acquisition_probe.asm`](../../native/motorola68000/amigaos/tests/assembler/acquisition_probe.asm): physical acquisition contracts.
- [`graph_publication_probe.asm`](../../native/motorola68000/amigaos/tests/assembler/graph_publication_probe.asm): graph/publication boundary.
- [`producer_probe.asm`](../../native/motorola68000/amigaos/tests/assembler/producer_probe.asm): private production.
- [`provider_resolution_probe.asm`](../../native/motorola68000/amigaos/tests/assembler/provider_resolution_probe.asm): dependency bindings.
- [`pager_components_harness.asm`](../../native/motorola68000/amigaos/tests/assembler/pager_components_harness.asm): leases/backing components.
- [`output_spans_harness.asm`](../../native/motorola68000/amigaos/tests/assembler/output_spans_harness.asm): output geometry.

For actual build/deployment commands read [native/README.md](../../native/README.md).
For what counts as fresh real-native proof read the
[parity contract](../../agents/rules/native-rust-parity-porting.md).
A harness, historical result, successful launcher or partial capture does not
establish current full-product parity. Native promotion also does not establish
complete Rust language, CPU-family or output parity. Compare a specific behavior
through both implementations and its fixtures before drawing that conclusion.
