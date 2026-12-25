# Reading the Rust implementation

This is a source map for the current checkout, not an architectural target.
Start with a small caller, follow one request through preparation and execution,
and only then open the implementation behind a VM operation. Rust hosts both
ordinary Rust processing and package-driven VM processing. “Rust” and “VM” do
not name two interchangeable complete assemblers.

## First establish the names

The workspace in [Cargo.toml](../../Cargo.toml) has fourteen members. Directory,
Cargo package and imported Rust crate are different namespaces. `cargo test -p`
uses the package name. `use` uses the crate name or a dependency alias.
All paths below are relative to this page.

| Directory under `crates/` | Cargo package | Rust library / common import | Responsibility |
|---|---|---|---|
| `opforge-types` | `types` | `types` | Shared values, symbols, source maps, diagnostics and contracts |
| `opforge-core` | `opcore` | `opcore` | Shared lexical, syntactic, expression, macro and scope services |
| `opforge-package` | `package` | `package` | Package descriptors, codecs and validation |
| `opforge-registry` | `registry` | `registry` | Family/CPU/dialect interfaces and resolution |
| `opforge-families` | `families` | `families` | Concrete instruction semantics and package definitions |
| `opforge-vm` | `vm` | `vm` | Package building, execution models and VM executors |
| `opforge-asm` | `asm` | `asm` | Stateful assembly passes and line processing |
| `opforge-engine` | `engine` | `engine` | Source graph, preparation, execution and artifact orchestration |
| `opforge-formatter` | `formatter` | `formatter` | Surface formatting and file-level formatting runs |
| `opforge-lib` | `libopforge` | `libopforge`, often aliased `api` | Public embedding facade and workflows |
| `opforge-cli-core` | `cli-core` | `cli_core` | CLI options, validation and reusable run adapter |
| `opforge-cli` | `cli` | `cli` | `opforge` executable, reporting and auxiliary binaries |
| `opforge-lsp` | `lsp` | `lsp` | `opforge-lsp` protocol executable and editor services |
| `opforge-ffi` | `ffi` | `opforge` | C ABI, built as both `rlib` and `cdylib` |

For example, CLI's dependency key `api` explicitly selects package `libopforge`.
The FFI library's `[lib] name = "opforge"` overrides package `ffi`. The default
CLI binary is `opforge`. Its package is still `cli`, not `opforge`.

These are the direct **workspace production dependencies**, read from each
member's `Cargo.toml`. External crates and dev-dependencies are omitted.

| Package | Depends on workspace packages |
|---|---|
| `types` | none |
| `opcore` | `types` |
| `package` | `types` |
| `registry` | `opcore`, `package`, `types` |
| `families` | `opcore`, `package`, `registry`, `types` |
| `vm` | `types`, `opcore`, `package`, `registry`, `families` |
| `asm` | `opcore`, `families`, `package`, `registry`, `types`, `vm` |
| `engine` | `opcore`, `asm`, `families`, `vm`, `package`, `registry`, `types` |
| `formatter` | `opcore`, `engine`, `families`, `registry` |
| `libopforge` | `asm`, `engine`, `families`, `formatter`, `opcore`, `registry`, `types`, `vm` |
| `cli-core` | `libopforge`, `engine` |
| `cli` | `cli-core`, `libopforge`, `engine`, `vm` |
| `lsp` | `families`, `libopforge` |
| `ffi` | `libopforge` |

The construction graph includes a dependency from `vm` to `families`, because
it builds models from concrete definitions. Distinguish that construction path
from generic execution. Cargo dev-dependencies also point back up the stack for
integration tests. They do not establish a production dependency cycle.

## Start at a front door

Read [CLI `main`](../../crates/opforge-cli/src/bin/opforge.rs) first: it only calls
`cli::run_main`. In [CLI `run_main`](../../crates/opforge-cli/src/lib.rs), find
`Cli::parse`, `validate_cli`, formatter dispatch and
`run_with_validated_cli_with_context`. Reporting and exit status stay here.
The reusable adapter is [CLI-core `run.rs`](../../crates/opforge-cli-core/src/run.rs):
find `Assembler::builder`. It translates validated options into public API calls.
Do not begin by reading the whole CLI library.

Next read [public `Assembler`](../../crates/opforge-lib/src/lib.rs), specifically
`Assembler::assemble`, `Assembler::prepare` and `Assembler::check`.
There is another `Assembler` in `asm::engine`. Qualify the names while reading.
The public type holds configuration, whereas the internal type owns mutable
assembly state. The public free `assemble` function is another supported entry.

`check()` normalizes output options before using the assembly workflow. It still
performs semantic work. Its purpose is to suppress artifact emission, including
metadata-driven outputs. `prepare()` retains reusable expanded state and metadata.
it is not a claim that emitted machine code has already been produced.

The [LSP executable](../../crates/opforge-lsp/src/bin/opforge-lsp.rs) instead enters
`lsp::protocol::run_stdio_with_registry`. The
[FFI library](../../crates/opforge-ffi/src/lib.rs) exposes C-compatible requests,
session handles and reports around `libopforge`. These clients should be studied
after the public facade, because neither defines an independent language.

## Follow source preparation before following instructions

The orchestration point is [engine `prepare_assembly_session`](../../crates/opforge-engine/src/lib.rs).
Its concrete sequence is:

1. `expand_source_file_with_context` constructs an `opcore::preprocess::Preprocessor`
   with defines, include roots and a provider-backed loader.
2. `root_module_id_from_lines` chooses the root module identity from processed text
   or derives it from the filename.
3. `AssemblerSessionConfig::resolve` resolves CPU and registry configuration.
4. `source_graph::load_module_graph_contextual` discovers and loads modules while
   retaining prepared root text and source origins.
5. When module template seeds and an owned binary reader are present, an assembler
   probe observes acquired module sites. Graph loading repeats until observations
   stabilize, with a 64-attempt error bound. Deferred missing-module errors are
   reported after discovery and acquired sites are retained in the source map.
6. The returned `PreparedAssemblySession` owns expanded lines, source map,
   dependencies, macro seeds and captured module parameters.

[Source graph loading](../../crates/opforge-engine/src/source_graph.rs) is more than
concatenating files. Read `load_module_graph_contextual`, `build_module_index` and
`load_module_recursive`. Search roots start with the root module's directory and
then explicit module roots. Entry modules are graph nodes. Rereading the root
would lose preprocessing results. Conditional discovery tracks compile-time
values and uncertainty. Reading every textual `.use` as an unconditional import
would misrepresent this code.

[Engine I/O](../../crates/opforge-engine/src/io.rs) separates `SourceProvider` from
`OutputSink`, with filesystem and memory implementations. This lets tests and
embedders supply virtual files without rewriting assembly semantics.
The loader borrows `&dyn SourceProvider`. The prepared result owns its text and
metadata rather than retaining that temporary loader borrow.

Do not substitute flat `expand_source_file()` output for resource-aware preparation.
Its source comments explicitly say that `.incbin` remains in returned text and
binary acquisition is deferred until an active assembly statement. The flat
`Vec<String>` cannot preserve resource origins or an owned reader. Consult
[active sources](../../crates/opforge-asm/src/active_sources.rs) and
[binary resources](../../crates/opforge-asm/src/binary_resources.rs) when studying
includes introduced during execution or binary dependency capture.

## Follow execution through the two major pass interfaces

In [engine orchestration](../../crates/opforge-engine/src/lib.rs), read
`run_assembly`, `run_prepared_assembly` and the private `run_assembly_with_prepared`.
The latter constructs `asm::engine::Assembler::with_cpu_and_registry`, installs
`make_runtime_line_router`, installs source resources and calls `layout_for_emission`.
It resolves the output plan and subsequently calls `pass2` with a listing writer.
The engine remaps diagnostics through the acquired or prepared source map,
collects requested dependencies and releases cached inputs before writing
image and linker output.

In [internal `Assembler`](../../crates/opforge-asm/src/engine.rs), read the struct,
`layout_for_emission`, `pass1`, `run_layout_pass` and `pass2`. Layout may repeat
until symbols and sections stabilize, including reachable-block relayout.
The engine records section lengths during layout and reserves the final
buffers for emission. Direct `pass1` callers can inspect the bytes after layout.
The limit `MAX_LAYOUT_STABILIZATION_PASSES` is eight. Forward references,
instructions that change width and pruned blocks can affect multiple scans.

For one line, start with [`AsmLine::process`](../../crates/opforge-asm/src/line.rs).
Both it and `process_cached_runtime_parse` call `begin_line` to reset diagnostics
and output state. Fresh and cached results meet in `process_parsed_line`, which
records traces and end spans before `process_ast_with_prepared` resolves shared
constructs. Follow
[`process_directive_ast`](../../crates/opforge-asm/src/asmline_directives.rs) for
a data directive and [`process_instruction_ast`](../../crates/opforge-asm/src/asmline_instruction.rs)
for an instruction. When directive handling returns `NothingDone`, a name beginning
with `.` becomes an unknown-directive error. It cannot fall through to encoding.

Shared assembly processing owns `.byte`, `.word` and `.org`. CPU packages own
instruction operands and bytes. `emit_vm_instruction` records relocation evidence
and checks VM fixups before appending bytes. The [Hunk target lookup](../../crates/opforge-asm/src/asmline_relocation.rs)
walks expressions for both instruction and data fixups. A trailing `.W` or `.L`
can select an instruction operand size. In data it remains part of the name.

For symbol reads, follow `find_scoped` in the same line processor. It searches
lexical scopes, the bare spelling and then imports. A dotted import owns its
qualifier even when the member is absent. On pass one a block can defer an
outer binding to allow a forward local definition. Compound values use their
own lexical table. `lookup_scoped_entry` checks presence, while
`resolve_scoped_entry` also enforces visibility before returning a borrowed entry.

The [symbol table](../../crates/opforge-types/src/symbol.rs) reuses the last
module position and a bounded set of exact key lookups. Follow
`symbol_position` for lookup and `retain_entries` for removal.
The lexical search and visibility checks still run for each use.

## Separate core services from package execution

[Core services](../../crates/opforge-core/src/services.rs) offer compact starting
points: `tokenize_line`, `parse_expression_tokens`, `parse_expression` and
`process_module_item`. Follow those into
[tokenizer](../../crates/opforge-core/src/tokenizer.rs),
[parser](../../crates/opforge-core/src/parser.rs) and
[expression evaluation](../../crates/opforge-core/src/expression.rs) as needed.
Macros, preprocessing, imports and scopes are shared language mechanisms in this
crate. “core” does not mean a library of CPU-specific encoders.

[Engine processing](../../crates/opforge-engine/src/processing.rs) routes requests
with `ExecutionMode`. For a compact example, read
`process_opcore_expression_request_with_mode`: Rust, VM and lockstep branches are
visible together. Lockstep collects a comparison report and chooses a continuation
head. It is a diagnostic execution mode, not proof of complete native parity.

[Runtime line routing](../../crates/opforge-engine/src/lib.rs), specifically
`EngineRuntimeLineRouter::parse_line`, tokenizes through the execution model and
routes the statement using the configured mode. Instruction operands can hand
expressions back to core processing, so the request path re-enters shared services
rather than following a single one-way pipeline. This is why selecting Rust mode
must not be interpreted as removing all package/model machinery from the process.

[VM bootstrap](../../crates/opforge-vm/src/runtime_bootstrap.rs) loads or builds
an execution model. Follow `bootstrap_execution_model` to
[`HierarchyExecutionModel`](../../crates/opforge-vm/src/execution_model.rs), whose
constructors accept a registry, package bytes or decoded hierarchy chunks.

For instruction selection, follow the [group lookup](../../crates/opforge-vm/src/execution_model/selector_bridge.rs)
to the [plan decoder](../../crates/opforge-vm/src/execution_model/selector_plan.rs)
and [candidate evaluator](../../crates/opforge-vm/src/execution_model/selector_encoding.rs).
The decoder prepares immutable fields from each attempted row.
The evaluator consults the current context and preserves package order,
including failures and callbacks before a candidate is rejected.

[VM builder](../../crates/opforge-vm/src/builder.rs), especially
`build_hierarchy_package_from_registry`, connects registered definitions to bytes.
[Package codec](../../crates/opforge-package/src/package.rs) owns descriptors and
validation. Successful decoding is a different responsibility from executing a
program. Keep integrity and bounds checks even when execution contracts change.

For the bundled Desktop registry, [the assembler build script](../../crates/opforge-asm/build.rs)
prepares the complete runtime package. [Runtime model selection](../../crates/opforge-asm/src/runtime_model.rs)
checks registry identity before using those bytes. Custom registries still
use the builder. Package paths and family directories remain explicit inputs.

For distribution, [build_vm_package](../../crates/opforge-cli/src/bin/build_vm_package.rs)
exports a common package and separate CPU packages in each family directory
when given `--family-dir DIR`.
The positional output path still writes one combined hierarchy with
`engine::build_default_runtime_package_bytes`. Native-package
construction also has [dedicated assembly-crate tooling](../../crates/opforge-asm/src/native_package_build.rs).

The VM crate contains several specialized machines, not one universal interpreter.
Use [VM exports](../../crates/opforge-vm/src/lib.rs) as an index, then read only the
operation you are tracing: selector, encoding, fixup, packed statement, macro,
value, state, or output execution. `vm_opasm` is the assembly-facing bridge.
`vm_opcore` exposes shared parsing/expression operations. Specialized executors
interpret package-provided work. Instruction-set decisions belong in definitions.

## Locate the actual instruction-set owner

[Family registration](../../crates/opforge-families/src/lib.rs) contains the four
`register_*_family_stack` functions. Engine's `build_default_asm_registry` invokes
them. Start with one stack, such as `register_mos6502_family_stack`, rather than
opening every CPU module. It registers the family and concrete CPU variants.

[Registry interfaces](../../crates/opforge-registry/src/registry.rs) define
`FamilyModule`, `CpuModule`, `DialectModule` and `ResolvedPipeline`.
[Family handler interfaces](../../crates/opforge-registry/src/family.rs) define
`AssemblerContext`, `FamilyHandler` and `CpuHandler`. These boundaries let target
code request symbol/address context without owning the whole assembler.
Concrete definitions live under [families](../../crates/opforge-families/src/lib.rs),
for example [MOS6502 module](../../crates/opforge-families/src/mos6502/module.rs).
Follow that module's referenced tables and handlers to explain a particular opcode.
The registry selects providers. Generic orchestration should not grow mnemonic
switches or family-specific operand cases.

## Recognize the state crossing each boundary

| Representation | Owner and reading purpose |
|---|---|
| `Token`, `Span`, `LineAst`, `Expr` | Core syntax. Inspect spans as well as values when following diagnostics |
| `AsmValue` | [Shared values](../../crates/opforge-types/src/asm_value.rs): scalar, relocation provenance, nested values, records, ranges, lists and structs |
| `SymbolTable` | [Symbols](../../crates/opforge-types/src/symbol.rs): definitions, visibility, modules and imports across passes |
| `SourceMap`, `SourceOrigin` | [Source mapping](../../crates/opforge-types/src/source_map.rs): physical/generated origin and resource context for expanded lines |
| Internal `Assembler` | Owns symbols, image, section/region maps, diagnostics, registry, replay observations and runtime caches |
| `AsmLayoutState`, `AsmSymbolScopeState`, `AsmOutputState` | [Line state](../../crates/opforge-asm/src/state.rs): grouped execution responsibilities |
| `ImageStore` | [Image backing](../../crates/opforge-types/src/image.rs) combines five-byte address and value records with indexed contiguous writes in a private temporary file |

The borrowed public `Assembler<'a>` and `PreparedAssembly<'a>` keep configuration
references valid for `'a`. Their referenced providers/options must outlive use.
The owned `AssemblerSession` and `PreparedAssemblySession` use owned configuration
for integrations that cannot retain those borrows. Prepared source can be reused,
but each execution still performs assembly with mutable pass state.

Inside assembly, `Rc<RefCell<...>>` shares caches/resources with dynamically checked
mutable access on the same thread. Do not mistake that for thread-safe sharing.
Reports share source lines through `Arc`. Default model initialization uses
`OnceLock`. Read these lifetimes separately: process-level model reuse, retained
prepared text, per-execution state and per-line borrows are different scopes.

## Follow bytes out, then return to tooling

[Output definitions](../../crates/opforge-asm/src/output.rs) hold root metadata,
sections, regions and output path/directive policy. Engine's `resolve_output_plan`
combines that metadata with caller overrides. Its `emit_linker_outputs`,
`emit_export_sections`, `emit_mapfiles`, `emit_labels_file` and
`emit_dependency_file` handle artifact orchestration through an `OutputSink`.
[VM output bridge](../../crates/opforge-vm/src/vm_opasm.rs) exposes payload builders
for binary, Intel HEX, S-record and linker outputs plus label/dependency rendering.
In `ImageStore`, writes of at least 8 KiB use one index entry and the raw bytes.
Shorter writes retain address and byte pairs. Binary output applies both kinds
in order. HEX and S-record output share `sorted_entries`. All three formats keep
the last byte written at an address.
Study one requested format through to the sink. Listing text and image payloads
follow different paths. A successful parse alone does not prove output correctness.

[Formatter `FormatterEngine`](../../crates/opforge-formatter/src/engine.rs) enters
`format_source_with_diagnostics` and `run_paths`. Its surface tokenizer/parser,
planner and renderer preserve formatting concerns without requiring a complete
assembly to emit machine code. [LSP](../../crates/opforge-lsp/src/lib.rs) adds
sessions, document state, workspace indexing, completion and navigation over the
public API. Study its validation runner for assembly-backed diagnostics and its
surface services for editor requests. Not every editor request is a full assembly.

[Stored-module readers and linking](../../crates/opforge-asm/src/stored_module/mod.rs)
are another distinct Rust responsibility. Their objects contain offsets and local
identities rather than process pointers. Parsing validates structure, while
package programs retain semantic ownership. The ordinary source assembler remains
an independent behavioral oracle for that path.

The native 68000 implementation is a separate implementation with its own state,
ABI and incomplete parity coverage. Shared package contracts do not make Rust
collections, host I/O, error handling or full control flow drop-in native code.
Use the native guide and real-native proof contract before claiming equivalence.

## Small reading and verification exercises

Run searches from the repository root. These narrow a symbol before opening its
file. They do not require building the workspace.

```sh
rg -n 'pub fn (assemble|prepare|check)' crates/opforge-lib/src/lib.rs
rg -n 'prepare_assembly_session|run_assembly_with_prepared' crates/opforge-engine/src/lib.rs
rg -n 'fn (layout_for_emission|pass1|pass2|run_layout_pass)' crates/opforge-asm/src/engine.rs
rg -n 'process_directive_ast|process_instruction_ast|starts_with' crates/opforge-asm/src/line.rs
rg -n 'trait (FamilyModule|CpuModule)|struct ResolvedPipeline' crates/opforge-registry/src/registry.rs
rg -n 'register_mos6502_family_stack|M6502CpuModule' crates/opforge-families/src
```

Two existing tests provide manageable course anchors:

* `public_api_prepares_and_runs_with_in_memory_io` in the public library demonstrates
  include preparation, root/default CPU inspection, an owned prepared session,
  and assertions on listing and Intel HEX bytes.
* `public_api_supports_assembler_check_without_outputs` in the same file demonstrates
  borrowed options, a VM execution request and absence of listing/HEX artifacts.

To run them later, use `cargo test -p libopforge <test-name>`. First predict the
assertions from the call chain, then compare with the body and result. Run one
active build batch at a time. After preserving needed diagnostics, follow the
repository contract's `make clean` requirement. Neither host test establishes
fresh real-native completion or parity.
