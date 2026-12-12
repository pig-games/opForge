# Architecture and data flow

opForge turns a source graph into assembled sections and output artifacts. Its
main separation is between shared source-language behavior, target-specific
semantics and the orchestration/storage needed to run them. Read the arrows as
responsibility boundaries, not as exactly one pass over each input.

## The Rust route

```mermaid
flowchart TD
    CLI[CLI / embedding / editor client] --> API[libopforge facade]
    API --> E[engine: preparation and run orchestration]
    E --> S[preprocessing and contextual module graph]
    S --> A[asm: passes, symbols, sections and layout]
    A --> C[opcore: shared language services]
    A --> V[VM execution model]
    V --> P[registry / family / package definitions]
    A --> O[output planning and artifact writers]
```

This is a call/responsibility view, not a Cargo dependency diagram. For example,
`vm` depends on `families` to build models from concrete definitions; it also
executes generic package programs. The [Rust map](rust.md) lists actual Cargo
dependencies and the names accepted by `cargo -p`.

Start at [CLI `run_main`](../../crates/opforge-cli/src/lib.rs), then the adapter
in [CLI-core](../../crates/opforge-cli-core/src/run.rs). The public
[`Assembler`](../../crates/opforge-lib/src/lib.rs) is a configured facade.
The internal [`asm::engine::Assembler`](../../crates/opforge-asm/src/engine.rs)
owns mutable assembly state. Giving both the same short name does not make
their responsibilities the same.

[Engine preparation](../../crates/opforge-engine/src/lib.rs), particularly
`prepare_assembly_session`, expands source with context, discovers modules and
returns retained lines, origins, dependencies and configuration. An executed
include can introduce a new import. When the acquisition probe is enabled,
preparation can revisit the graph and retain the sites it discovered. This is
a different reason to repeat work from instruction sizing later in assembly. The
[source graph](../../crates/opforge-engine/src/source_graph.rs) accounts for
configuration and conditional discovery. It is not just file concatenation.

Assembly then parses/processes statements, evaluates expressions, records
definitions and references, lays out sections and emits bytes. Forward values,
conditional ownership, reachability and section mapping can require replay and
stabilization. “Two passes” is a useful introduction, not an exact bound on work.
`pass1`, `finish_reachable_block_layout` and `pass2` in the internal engine show
the actual sequencing.

Shared `.byte`, `.word`, `.org`, scopes, conditionals and macro behavior belong
to shared processing. Read [directive routing](../../crates/opforge-asm/src/asmline_directives.rs)
and `AsmLine::process_ast` in [line processing](../../crates/opforge-asm/src/line.rs).
An unresolved dot-prefixed statement is rejected before instruction encoding.
Supported target configuration directives still configure package-owned target
behavior through the appropriate interface.

Instructions enter [instruction processing](../../crates/opforge-asm/src/asmline_instruction.rs).
Depending on the active family/model, package VM routes and specialized family
callbacks are present. Do not assume the source has already achieved an ideal
“all semantics in bytecode” endpoint. The instruction result includes effects
needed by layout and relocation, not just bytes.

## The native route

```mermaid
flowchart TD
    M[main.asm / Shell adapter] --> A[Assembly request and result ABI]
    A --> E[opforge.library or linked engine]
    E --> D[assembler driver]
    D --> F[frontend acquisition and preparation]
    F --> C[captured source and packed prepared records]
    C --> U[module compilation and interface publication]
    C --> R[root/direct assembly execution]
    U --> I[.ofi configuration / freshness metadata]
    U --> B[.ofm module objects]
    B --> L[final selection, layout and linking]
    R --> L
    L --> W[output writers]
    PK[target runtime package] --> F
    PK --> U
```

The object branch shows private module compilation. Root/direct work can execute
without becoming a separate `.ofm`; follow the actual producer/admission route.

Start by identifying the build configuration. The package builder defaults to
a small Shell client that opens `opforge.library`. Direct assembly of `main.asm`
without engine defines links the driver from source. An archive-linked form also
exists. In all three, follow the request and result across the API boundary.
Runtime linking and external CPU support are independent choices. A standalone
engine can still read target packages from disk.

Open [native `main.asm`](../../native/motorola68000/amigaos/main.asm) and then
the [driver](../../native/motorola68000/amigaos/assembler/driver.asm).
The [native map](native.md) names the owning modules behind these boxes.
`.use` establishes module interfaces/dependencies; `.include` brings source
facets into a compilation context. A small top-level file with many includes
does not itself demonstrate a small implementation.

The native frontend works through compact binary representations and numeric
bindings. Captured source, prepared records, package programs and final object
data are different lifetimes. Original spelling is still needed at acquisition,
substitution, publication and diagnostic boundaries; do not infer that every
runtime name lookup or retained string has disappeared.

Native module compilation publishes interfaces and relocatable module objects.
On the native side, `build/ofm` is the default persistent object directory.
The normal incremental path can reuse `.ofm` objects and `.ofi` configuration
information after checking current inputs. Final linking selects retained units
and applies placement/fixups. An early configuration hit is not by itself final
object admission. The two artifacts are explained in [packages and VMs](packages-and-vms.md).

Bounded disk storage permits smaller memory use, but its buffers, I/O and
lifetime rules are part of the implementation cost. Avoid reasoning about peak
memory from the sum of final object file sizes: simultaneous source/prepared
storage, symbols, interfaces, package data and output buffers also matter.

## A useful trace to carry through the code

For `lda #COUNT`, with `COUNT = 1+2`, ask these questions in order:

1. Which source context selects 6502 and resolves the spelling `COUNT`?
2. Which layer recognizes the statement and its immediate operand?
3. Which layer parses/evaluates the expression and preserves its value meaning?
4. Which target definition chooses the encoding `A9 03`?
5. Which section owns those bytes, and what would need a relocation instead?
6. Which writer turns the assembled state into a raw file or another format?

Then repeat the trace for `.word worker.entry`. A logical symbol address must
be rebased after section placement; an early number alone is insufficient.
The [mapped-worker regression](../../crates/opforge-asm/src/tests/reachable_block_relayout.rs)
checks both bytes and final labels. Retain an entire reachable `.block`, including
internal fall-through code. A label with no direct references is not evidence
that its following instructions are dead.

## What is shared, and what is deliberately different?

| Concern | Rust | Native |
|---|---|---|
| Source orchestration | Engine, providers, contextual graph | CLI, frontend, coordinator and module owners |
| Working representation | Strings, tokens, ASTs and typed state across stages | Captures, packed records, numeric plans and bounded stores |
| Target behavior | Registry/family definitions and VM model | Prepared target runtime package plus VM executors |
| Module object reuse | Native object readers exist as tools/tests | Normal `.ofi` / `.ofm` incremental assembly path |
| Outputs | Engine planning and format builders | Native link state and format writers |
| Correctness evidence | Focused/unit/reference tests | Fresh guest execution compared with the Rust oracle |

The normal Rust assembler is the source-level oracle; its native-object reader
is not evidence that it uses native incremental storage. Host VM lockstep also
does not execute the Amiga binary. Consult the
[native proof contract](../../agents/rules/native-rust-parity-porting.md) when a
claim depends on actual native completion.
