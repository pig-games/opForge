<!-- SPDX-License-Identifier: GPL-3.0-or-later -->

# opForge Assembler VM Path Guide (v0.1 Draft)

Status: first draft working guide  
Last updated: 2026-12-24

See also:
- [Desktop measurements](performance/vm-efficiency.md#desktop-rust-assembly-on-apple-silicon)
- [VM Boundary & Protocol Specification (v1)](vm-boundary-protocol-v1.md)
- [libopforge Execution Modes and Lockstep Guide](libopforge-execution-modes-and-lockstep-guide.md)
- [libopforge Developer Guide](libopforge-developer-guide.md)

## 1. Purpose

This guide explains the current VM-oriented assembly path in opForge from the point where a source file is handed to the assembler to the point where bytes and output artifacts are emitted.

It is written as a human-oriented walkthrough rather than a normative specification. The goal is to make it easy to answer questions like:

- Where does the Rust host stop and the VM path begin?
- Which steps still belong to ordinary Rust orchestration?
- How do tokenization, parsing, expression work, and instruction encoding fit together?
- Which VM instruction sets exist, and what does each one do?

### Current bytecode version policy

Before 1.0, only the latest supported state of each VM contract is retained.
Version identifiers validate package/executor agreement; they do not require
backward-compatible execution of old bytecode. Change affected package generation
and Rust/native consumers together and remove superseded program versions.
The prepared BS41 tokenizer header carries the resolved package case policy in
its word at offset 4: 0 = ASCII lowercase, 1 = preserve spelling, 2 = ASCII
uppercase. Zero retains the production default. Native capsule validation rejects
other values; activation installs the policy alongside the state table and step
budget. Identifier scans and generic identifier/register emits apply this policy,
retain a trailing prime, and preserve the original half-open source spans.

Each semantic executor now has its own v1 contract and an explicit program kind.
Canonical OPCP revision 2 validates kind and revision once; native BS41 carries
only kind and bounded byte spans. See the [current VM contracts](plans/native-vm-consolidation.md).
This policy does not remove the need to check assembly-source behavior.

### Operand grammar ownership

Generic data/location directives such as `.byte`, `.word` and `.org` belong to
shared core processing for every CPU. CPU/family-specific operand parsing and
instruction encoding are not part of their execution path. In statement position,
a leading dot selects shared directive/macro/segment handling. An unresolved dot
name is a shared diagnostic, never an instruction-selection fallback. The older
Rust parser also uses core expression grammar for these statements.

The current Rust statement parser uses `SetMnemonic` for instruction operands and
`SetDotMnemonic` for core directive expressions. The builder carries that grammar
choice through expression requests and checkpoints; deferred directive parsers
explicitly request core grammar. Core operands do not consult family addressing
parsers. Parentheses group core expressions; instruction parentheses can describe
indirection. The already-accepted immediate marker in forms such as `.byte #1`
continues through the shared wrapper.

Single literal, identifier and register instruction operands also use the existing
shared expression contract, preserving its validation, errors and spans. Compound
instruction surfaces still consult family extensions where required. This removes
unnecessary host consultations without claiming that every helper executes bytecode
or that all target-specific callbacks have been eliminated. The Rust-side native
request adapters carry the same distinction; real native execution is a separate
qualification boundary. Native PRVM's directive result and the CLI source-fallback
parser both retain statement kind before omitting the leading dot from mnemonic
text. Native sizing/emission use that kind to keep directives out of instruction
selection. Directive expression extensions preserve scoped/imported symbol lookup
while omitting selected-instruction shape inference. The underlying native scalar
expression compiler still targets its local EXVM v1 program; this routing boundary
does not establish equivalence to Rust's EXVM v1 expression grammar. Shared native numeric emission uses the active package's
[CPEX v2 data byte order](cpu-execution-properties-v2.md), including after CPU
switches; Rust shared emission prefers the same property. The
[boundary plan](plans/package-execution-boundaries.md) records exact native/Rust
comparisons for both byte orders. See the [boundary probe](performance/vm-efficiency.md#target-callback-boundary-probe).

## 2. Short Version

The Rust host loads the sources, builds the module graph and expands
macros. It owns layout passes, symbol state, diagnostics and output.
The VM handles tokenization, parser programs, expression processing and
package instruction selection and encoding for the active target.

- [`run_one`](../crates/opforge-cli-core/src/run.rs) translates CLI options into an assembly request.
- [`prepare_session`](../crates/opforge-engine/src/lib.rs) loads sources and prepares the session.
- [`run_assembly_with_prepared`](../crates/opforge-engine/src/lib.rs) coordinates passes and outputs.
- [`EngineRuntimeLineRouter`](../crates/opforge-engine/src/lib.rs) routes a line through the selected execution mode.

### 2.1 Current `opcore` VM coverage

| Area | Current state | Notes |
|---|---|---|
| Expression requests | VM-backed path exists | Engine expression routing supports `ExecutionMode::Vm` and `Lockstep` for `opcore` expression requests: [`crates/opforge-engine/src/processing.rs#L62-L123`](../crates/opforge-engine/src/processing.rs#L62-L123) |
| Expression parse/eval in assembler flow | VM-backed authoritative path exists | On the authoritative `EXVM v1` path, `.opcore` runtime helpers emit `PortableExprProgram` directly for covered forms and hand that tape to `EXPR v1`; the Rust `Expr` backend remains compatibility/debug output rather than the canonical seam. |
| Module-item routing surface | VM-backed path exists | `route_module_item_line_with_model(...)` and `process_module_item_request_with_model(...)` can recognize module-item forms through the VM-backed line parser: [`crates/opforge-engine/src/processing.rs#L150-L174`](../crates/opforge-engine/src/processing.rs#L150-L174), [`crates/opforge-vm/src/vm_opcore.rs`](../crates/opforge-vm/src/vm_opcore.rs) |
| Preprocessor | Host | [`expand_source_file_with_context`](../crates/opforge-engine/src/lib.rs) expands the root and records dependencies. |
| Macro expansion | Host and VM | [`AsmMacroProcessor`](../crates/opforge-asm/src/preprocess.rs) expands definitions. The [statement invocation VM](../crates/opforge-vm/src/statement_invocation_source.rs) handles package matching. |
| Module discovery | Host | [`parse_graph_line`](../crates/opforge-engine/src/source_graph.rs) parses source during discovery. |

## 3. End-to-End Pipeline

```mermaid
flowchart TD
    A["Source file (.asm/.inc)"] --> B["Rust host: preprocess includes and defines"]
    B --> C["Rust host: load module graph"]
    C --> D["Rust host: expand macros and combine lines"]
    D --> E["Rust host: prepare execution session"]
    E --> F["Rust host: pass 1 / pass 2 loop"]

    subgraph HOT["Per-line VM-backed hot path"]
        G["Tokenizer VM"]
        H["Parser VM"]
        I["EXVM expression parser VM"]
        X["EXPR portable evaluator VM"]
        J["Selector + encode bytecode VM"]
    end

    F --> G
    G --> H
    H --> I
    I --> X
    X --> J
    J --> K["Rust host: symbols, image, listing, hex/bin/map/labels"]
```

## 4. Stage-by-Stage Walkthrough

### 4.1 CLI or host request setup

The common CLI path starts in `run_one`, which converts CLI configuration into an `Assembler::builder(...)` call and then invokes `assemble()`. See [`crates/opforge-cli-core/src/run.rs`](../crates/opforge-cli-core/src/run.rs).

At this point the work is still purely host-side. No VM has run yet.

### 4.2 Source expansion and preprocessing

The [engine](../crates/opforge-engine/src/lib.rs) uses
`expand_source_file_with_context` during session preparation. It applies the
source profile, include roots and defines, and records the physical origins
and dependencies of the expanded lines.

After preprocessing, [the engine](../crates/opforge-engine/src/lib.rs) reads
the sorted file list and takes ownership of the expanded lines and matching
origins. [Active includes](../crates/opforge-asm/src/active_sources.rs) use
the same consuming operation after successful preprocessing.

### 4.3 Module graph loading and module-item scanning

The [graph loader](../crates/opforge-engine/src/source_graph.rs) starts
from the prepared source. `load_module_graph_contextual` also handles
dependencies discovered during assembly. A discovery pass can observe
new imports from active macro invocations. Each retry starts with the
original prepared source.

The [source graph](../crates/opforge-engine/src/source_graph.rs) scans
the prepared root for active module declarations once. Entry selection,
the module index and graph discovery share those names and positions.
They refer to the supplied prepared text, which can differ from the file
on disk. Expanded module contents still undergo their own checks.

Declaration discovery scans from the start through the last possible
`.module`. Import discovery does the same for `.use`. A dot, optional
whitespace and a matching name prefix suffice to retain a row. Quoted
and commented occurrences can only extend the scan. The shared parser
determines actual declarations and imports in their original conditional
and lexical context.

`scan_module_starts_from_processing` and `parse_graph_line` use the host
parser during discovery. Potential imports affect scheduling. Only
configured imports and active discoveries load dependencies.
`visit_module_uses` tracks conditional activity and writes while scanning.
The configured scan keeps the selected directives for macro visibility.
`load_module_recursive` checks cycles and conflicting parameters even
when a module was visited earlier. It orders each module once and keeps
its physical source locations attached through expansion.

Prepared and executing [source maps](../crates/opforge-types/src/source_map.rs)
share the initial origin list. Appending lines during execution makes the
list private to that execution and preserves earlier line numbers.

A [source origin](../crates/opforge-types/src/source_map.rs) stores a shared
structured action only for generated macro operations. Ordinary physical
lines keep their existing file, line, syntax and binary lookup context.
Cloning a map and replacing an action leaves the earlier map unchanged.

### 4.4 Macro expansion and combined source creation

The [module loader](../crates/opforge-engine/src/source_graph.rs) expands
modules in dependency order. The host tracks visibility, private bindings,
source origins and expansion order. Some sources require expansion at the
active invocation site.

The [macro processor](../crates/opforge-core/src/macro_processor.rs) shares a
completed statement definition across invocation and import views. The lookup
name can be an alias or a qualified name. A change to the required syntax or
private binding belongs to that copy. The [assembler hooks](../crates/opforge-asm/src/preprocess.rs)
use the [statement VM](../crates/opforge-vm/src/statement_invocation_source.rs)
to select an invocation before substitution.

[Macro expansion](../crates/opforge-core/src/macro_processor.rs) reads the
label, indentation and dotted name once per line. Built-in macro directives
allow whitespace after the dot. An invocation requires its name immediately
after the dot. Statement parsing still uses the registered statement hooks.

The [statement scope](../crates/opforge-core/src/macro_processor/statement_scope.rs)
builds a view of caller-visible names only when the processor needs it.
Definitions, imports and seeding invalidate the view. Export consumes the
table. Private helper calls borrow the declarations of the defining
module. Each invocation still runs the VM matcher with its current source
and validates the selected declaration. A [package spelling check](../crates/opforge-vm/src/packed_statement_vm/head.rs)
rules out impossible declaration heads before tokenization.

The [macro processor](../crates/opforge-core/src/macro_processor.rs)
uses the definition found during name lookup for both argument parsing
and expansion. Ordinary calls borrow it. An instruction-list parameter
requires a copy before capture mutates the processor. Invocation arguments,
generated labels and capture state still belong to the individual expansion.

[Active source traversal](../crates/opforge-asm/src/active_sources.rs)
borrows a range of physical origins while it processes a call. After the
processor and its hooks have run, `expand_active_changes` can return
`None` for one unchanged line. A successful expansion with no lines
consumes the original row. Emitted rows keep their source locations.
The [Motorola adapter](../crates/opforge-families/src/m68k/mot_source.rs)
owns equate spelling and operand rewrites. The adapter checks visible
names and declaration order in the current pass.

The [Desktop preprocessor](../crates/opforge-asm/src/preprocess.rs) records
statement definitions and invocations as ordered events, including checks
that end in errors. `take_runtime_processing_traces` converts those events
into processor requests and empties the event list.

### 4.5 Session preparation and runtime-model setup

[`prepare_assembly_session`](../crates/opforge-engine/src/lib.rs) returns
prepared lines, a source map, dependencies and module metadata.
`run_assembly_with_prepared` creates the assembler and installs the runtime
line router and package model. After layout it plans outputs, runs the
second pass and emits the requested artifacts.

For bundled Desktop builds the [assembler build script](../crates/opforge-asm/build.rs)
serializes the [built-in registry](../crates/opforge-families/src/lib.rs) with
the same [package builder](../crates/opforge-vm/src/builder.rs) used at runtime.
The embedded package includes every registered target. The distribution
export applies its own eligibility rules. Registering another CPU or family
invalidates the [registry identity](../crates/opforge-registry/src/registry.rs).
The [assembler bootstrap](../crates/opforge-asm/src/runtime_model.rs) then
builds the package for that registry. Explicit package paths, family
directories and unbundled installations retain their own selection and
error handling.

The AmigaOS runtime starts from the same semantic definitions. Its native
tables have a different representation and target coverage. Desktop
continues to load and validate the full portable package. Neither build
needs an additional runtime package format for this optimization.

[Package validation](../crates/opforge-package/src/package/codec.rs)
checks program IDs in input order. The uniqueness key includes the owner
kind and the ASCII case-folded owner and program names. Full-schema records
are already checked while decoding. Compact records and the package
producer apply the same validation before checking an ID for duplication.
The loader reuses the semantic programs checked for compact operand records.

Within an [execution model](../crates/opforge-vm/src/execution_model.rs),
each requested CPU or alias can reuse its default hierarchy and expression
budgets after the first resolution. A request for another dialect goes
through normal resolution. A missing or blocked default still allows an
explicit valid dialect. A cache entry holds neither evaluated values nor
line-specific errors.

### 4.6 Pass 1 and pass 2 are host-owned

The [assembler](../crates/opforge-asm/src/engine.rs) owns layout,
stabilization and final emission. Each pass tracks symbol and section state,
checks structural errors such as unclosed conditionals, and collects requested
traces and lockstep reports. Reusing the syntax of a line still requires
evaluating it in the current pass, scope and address context.

The engine calls `layout_for_emission`. During retries it can track each
section's append length without retaining a discarded copy of its payload.
The [address update](../crates/opforge-asm/src/line.rs) checks relocation
bases and offsets against the append position, which may differ from
the program counter. Reopening a section resumes its own count. After
stabilization the measured lengths serve as capacity hints for emission.
The public `pass1` and `pass1_if_graph_closed` methods retain the usual
section data for callers that inspect the result before `pass2`.

The [scope stack](../crates/opforge-core/src/scope.rs) records segment
boundaries in one dotted path. A [symbol lookup](../crates/opforge-types/src/symbol.rs)
can use a borrowed prefix and leaf. Lookup folds ASCII case in the same
way for short and long keys. A dotted import owns its qualifier even if a
forward target is missing. Bare names retain their lexical, global and
import precedence, including shadowing by forward block declarations.

For [typed values](../crates/opforge-asm/src/line.rs), a scope adds a prefix
to the name. If no key in a small table ends in that spelling under ASCII
case folding, the assembler can rule out every lexical scope and the global
name together. An import can rename an item, so it still needs resolution.
A capacity limit bounds the scan even after removals.

[Binding resolution](../crates/opforge-asm/src/asmline_eval.rs) checks
loop variables, scoped values and visible entries in order. Deciding
whether to evaluate a typed value can borrow the binding. For a symbol
entry, a recorded relocation takes precedence over an absolute declaration
and then an inferred section. A dotted scalar offset still resolves its
fields during evaluation, including any diagnostics. The check keeps no
result between operands or across passes. The [test for a relocation
target](../crates/opforge-asm/src/asmline_relocation.rs) keeps the scoped
binding alongside the name used for relocation metadata. A private entry
can affect target classification even if a read would fail. Each decision
still checks the active iterator and current relocation state.

A visible scalar covering the entire dotted name takes precedence over
shorter record prefixes. An attached value or an unresolved field still
needs the owner check.

The [dependency traversal](../crates/opforge-types/src/symbol.rs)
uses a stable ordering for roots and outgoing references. Visiting a
name assigns its importer. A queued root can still be reached first
through a different module.

When an imported section has references outside blocks, the [layout
pass](../crates/opforge-asm/src/engine.rs) borrows its labels and copies
the target list once while recording the individual dependencies. Root
sections contribute their references directly. Registration borrows the
declared module name when present. It takes priority over a matching
module prefix. Each source spelling retains its own set of targets.

Each Desktop symbol table remembers up to 32 spellings of at most
128 bytes. It can reuse a position or a miss only when the entry count
and every byte of the key match, including the separator in a scoped
name. A different case, a slot collision or a longer name takes the
ordinary lookup path. Adding a name changes the count. Removing names
clears the slots before the index is rebuilt. Reads always use the live
entry for value and visibility. Registered module positions are stable,
so an exact name match can reuse the previous module position.

An [import lookup](../crates/opforge-types/src/symbol.rs) can borrow an
existing entry’s canonical full name when resolving an expression. A forward
reference still carries its qualified spelling. The same alias and ambiguity
rules select the target. Visibility checks still run when reading the binding.

[Deferred references](../crates/opforge-asm/src/asmline_references.rs)
share the use-site scope when consecutive uses have the same owner,
module and section. An imported prefix is fixed at the use site. After
layout, resolution tests the longest possible member owner first and
walks each lexical path from inner to outer scope. This preserves the
order in which forward declarations can claim a reference.

For reachable block layout the [symbol table](../crates/opforge-types/src/symbol.rs)
starts with explicit output roots, references in modules that are not
imported and unowned references from sections that are emitted directly.
Sorting preserves the input order of names that tie under ASCII folding.
For roots collected from a hash table, that order can vary between
independently constructed tables. An ordered map records the first visit
and returns units in key order with each chosen spelling and importer.

### 4.7 The line hot path

In [line processing](../crates/opforge-asm/src/line.rs), `AsmLine::process`
resets per-line state and calls `parse_runtime_line`. The runtime parse cache
groups entries by CPU, package, parser options, trace setting and route.
Within a group the key pairs a line number with the complete source
spelling stored as an immutable boxed string. A miss goes
through the active execution model and router. With the
[`EngineRuntimeLineRouter`](../crates/opforge-engine/src/lib.rs) installed,
the VM model tokenizes the line and routes the statement through the editor
and processor.

[Repetition scans](../crates/opforge-asm/src/repetition.rs) reuse the regular
route when available. A router without a cache key keeps the dedicated scan
path even with caching disabled. A [prepared line](../crates/opforge-asm/src/prepared_line.rs)
can supply the same immutable parse through `process_cached_runtime_parse`.
Loop matches and family instruction routes allocate storage only when
needed. Each execution retains its own diagnostic, processing trace
and lockstep handling.

All successful paths meet in `process_parsed_line`. It collects the trace
and lockstep report, records the end span, then passes the AST to
`process_ast_with_prepared`. A parser error records its own span and diagnostic
before returning to the pass driver.

[Cached parses](../crates/opforge-asm/src/line.rs) retain traces only when
supplied and lockstep reports only when they have matches or divergences.
An explicitly requested empty trace is still present. Replaying a cached
line adds its events to the caller’s report on each pass.

The parser keeps end-token text until it can report a syntax error. A
successful cached parse retains the end span. Only a physical line can
supply a prepared parse. Rewritten text goes through the context and
spelling cache.

The prepared line number comes from the source index. The loop cache
distinguishes an unvisited opener from one with no matching end. The
optional route can still be replaced after a change in CPU or mnemonic.

The [address checks](../crates/opforge-asm/src/line.rs) apply the CPU address
limit on every pass. A failed check formats the instruction or section
name for its diagnostic.

For a repeated fill, the [data writer](../crates/opforge-asm/src/line.rs)
validates and encodes the first unit and repeats its bytes in target order.
A zero count skips the unit fit check because no bytes will be written.

### 4.8 Tokenization

[`tokenize_parser_tokens_with_model`](../crates/opforge-vm/src/vm_opasm_parse.rs)
requests portable tokens, maps them back to core tokens and computes the
end-of-line parser metadata.

[`HierarchyExecutionModel::tokenize_portable_statement_for_assembler`](../crates/opforge-vm/src/execution_model/tokenizer_bridge.rs)
connects the assembler to the tokenizer. Rust resolves the active hierarchy
and token policy. [`RuntimeModelCore::tokenize_with_vm_core`](../crates/opforge-vm/src/runtime_model_core.rs)
executes the tokenizer VM with budget checks.

### 4.9 Statement parsing

The [parser bridge](../crates/opforge-vm/src/vm_opasm_parse.rs) resolves
the parser contract and program and checks the line budget.
[`parse_line_with_parser_vm`](../crates/opforge-vm/src/execution_model/parser_vm.rs)
checks the contract and program versions and dispatches to the
[statement parser](../crates/opforge-vm/src/execution_model/statement_parser_vm.rs).

The program can inspect tokens, branch, save and restore checkpoints,
parse operand expressions and build the line AST. The interpreter checks
its step budget as it runs. The [package builder](../crates/opforge-vm/src/builder.rs)
supplies the default family parser program.

### 4.10 Expression parsing and evaluation

Expression work sits in the `.opcore` VM surface, but it is split into two
separate VM contracts:

- `EXVM` is the expression parser VM. On the authoritative v1 path it consumes
    a token slice and emits `PortableExprProgram` directly for the covered
    grammar, while retaining a Rust `Expr` output backend for compatibility,
    debugging, and explicit fallback-only shapes.
- `EXPR` is the portable expression evaluator VM. It evaluates that
    `PortableExprProgram` rather than depending on a mandatory post-parse Rust
    AST-lowering seam.

The [runtime bridge](../crates/opforge-vm/src/vm_opcore.rs) parses expression
tokens and evaluates programs under the selected family contract. The
assembler can compile scalar and shape-preserving expressions with
[`compile_core_expr_to_portable_program`](../crates/opforge-core/src/expr_vm.rs#L651) and
[`compile_core_expr_to_portable_program_shape_preserving`](../crates/opforge-core/src/expr_vm.rs#L836).
The first symbol keeps its original spelling in the program's first slot.
The compiler indexes later spellings separately. Repeating a symbol uses
its original index, including when all 65,536 indices are occupied.

[Member binding](../crates/opforge-asm/src/asmline_member_bindings.rs)
identifies the declaration that owns a qualified name before the remaining
fields are interpreted. A deferral check needs only that owner. Evaluation
can borrow an unchanged literal or simple name. The [constant resolver](../crates/opforge-asm/src/asmline_constants.rs)
collects dependencies and determines scalar eligibility in the same walk,
visiting names even after a structured value has ruled out a scalar result.

`PRVM` owns statement and operand-shape parsing. When a parser VM program uses
`ParseOperandExprRange`, the subcall boundary is the pure expression token range
inside that operand. That range is routed to authoritative `EXVM` coverage; CPU
family operand wrappers remain outside `EXVM`. Examples of operand shapes that
stay in PRVM/opasm handling include immediate operands, m68k tuple,
postincrement and predecrement forms, register pairs, bitfield suffixes, and
long-indirect bracket forms.

Section [6.4](#64-portable-expression-evaluator-vm-expr) describes the evaluator.

Covered scalar leaf, unary, arithmetic, shift, comparison, bitwise/logical,
ternary, string-literal, and transparent scalar-wrapper expressions are now
lowered directly into `EXPR v1` bytecode and executed by the v1 scalar runtime.
The default family `EXPR` contract now resolves to `EXPR v1` for that scalar
coverage.

String-literal reduction still crosses the host boundary through
`eval_string_literal(...)`, but the bytecode carrier and scalar evaluation
ownership are now on the `EXPR v1` path. Immediate, indirect, and long-indirect
wrapper nodes are treated as transparent scalar wrappers on that path.

Structural value nodes are now part of the landed `EXPR v1` path as well.
Lists, ranges, struct types, struct literals, member access, and index access
can execute as typed values under `EXPR v1`, and shape-preserving evaluation is
available when a caller needs the structural result directly.

Scalar-only assembler callers still do not receive implicit structural
reductions. The `EXPR v1` scalar path emits an explicit `RequireScalar` boundary, so an
irreducible list, range, struct type, or struct instance fails with a
deterministic diagnostic instead of silently falling back to host reduction.

`PRVM` and opasm still own operand-shape parsing outside the pure expression
token range. For scoped repetitions, the assembler captures immutable typed
iteration records at scope close and resolves qualified names there; shared
`EXPR v1` owns index/member selection, scalar projection and arithmetic over
those records, preserving section provenance.

This is an important design point: the line parser may still hand expression
slices to the expression layer, but parsing and evaluation are separate VM
contracts. `EXVM` owns covered mathematical expression syntax and now emits the
canonical portable tape directly on the authoritative path, while `EXPR`
executes that `PortableExprProgram` rather than re-walking the original text or
requiring a mandatory Rust AST-lowering seam.

On the authoritative `EXVM v1` parser path, covered expression grammar is
handled by real v1 bytecode rather than by the host-side
`RuntimeExpressionParser`. The host parser remains available only for explicit
legacy compatibility parsing and direct parser tests; it is not authoritative
for the covered `EXVM v1` grammar surface.

On the authoritative `EXVM v1` plus `EXPR v1` path, covered assembler
program-returning callers now follow `tokens -> EXVM bytecode ->
PortableExprProgram -> EXPR v1` as their primary seam. The older Rust `Expr`
backend and legacy core-expression compiler seam remain explicit compatibility
and debugging paths rather than the default carrier for covered authoritative
forms. For certified families, pass-2 unknown-symbol, budget, and
scalar-boundary failures stay on the VM error surface instead of silently
retrying host AST evaluation.

That authoritative eval default now includes the `motorola68000` family in
addition to the earlier `mos6502` and `intel8080` families. Within that family
scope, covered `m68000`, `m68010`, `m68020`, `m68030`, `m68040`, and full
`m68080` expression-bearing callers stay on the same authoritative parser/eval
path under their existing legality gates, including the audited `m68080`
integer, AMMX, Apollo-gated, and `fpu 68080` expression-bearing forms.

Call expressions and placeholder nodes are therefore deterministic out-of-scope
failures on the authoritative `EXVM v1` path rather than hidden fallbacks into
host parsing. PRVM/opasm still owns statement parsing and operand-shape parsing
outside the pure expression token range.

Host scalar evaluation is now non-default on those authoritative families. The
remaining explicit escape hatches are:

- the `FORCE_HOST` expression-eval override controls,
- provisional pass-1 unresolved-symbol placeholder evaluation when a caller
    still needs a temporary numeric value before symbol finalization.

These scalar controls do not bypass typed-record selection or provenance
semantics for scoped repetition values; those remain defined by shared
`EXPR v1`.

### 4.11 Instruction candidate selection and byte emission

The [assembler](../crates/opforge-asm/src/asmline_instruction.rs) enters
`process_instruction_ast` after shared directive handling. The package route
can encode before family callbacks. The [encoding bridge](../crates/opforge-vm/src/execution_model/encoding_bridge.rs)
supports both resolved operands and expressions.

For package selection, the [selector bridge](../crates/opforge-vm/src/execution_model/selector_bridge.rs)
uses the resolved owner order, mnemonic and shape. Desktop keeps the
package rows in their original order. After the scan limit and widening
checks, the first candidate attempt in a group allocates one slot per
row. The execution model decodes each [operand plan](../crates/opforge-vm/src/execution_model/selector_plan.rs)
only when it first tries that row. The plan holds no symbol values,
operand results or relocation decisions.

The [selector implementation](../crates/opforge-vm/src/execution_model/selector_encoding.rs)
evaluates steps and sources in order. An invalid field reports its error
only if execution reaches it. Match steps evaluate the same predicates
and callbacks without collecting a vector of values. Encoding and fixup
programs still run on the VM. A candidate can evaluate an expression or
request layout stabilization before a later step rejects it. A match, a
rejection and a malformed plan have distinct outcomes. Indirect register
projections validate each source before testing the requested operand,
tuple position, qualifier and register class.

A [selection](../crates/opforge-vm/src/execution_model/selector_bridge.rs)
can compile the first operand's expression once and reuse the program
within that call. Every request evaluates it against live assembler state.
Results, layout requests, diagnostics and the expression budget remain
specific to that evaluation.

The selector resolves the package owner IDs in dialect, CPU and family
order once per selection. Register lookups and implied-form checks use
the same order as the encoding, fixup, branch and value programs. Each
program still checks its kind and uses the selected package bytecode.
Already lowercase mnemonic and shape keys stay borrowed.

The [selector input](../crates/opforge-vm/src/execution_model/encoding_bridge.rs)
borrows a fixed shape name for zero, one or two operands. Longer forms
build a name from each component. An immediate destination in a pair
keeps its wrapper except in the register-immediate form.

A [package selection](../crates/opforge-vm/src/execution_model/selector_bridge.rs)
carries the mnemonic ID and owner order into the final encoder for the
same request. Family resolvers can map the spelling and therefore perform
their own lookup. Both routes enforce the candidate budget.

A selection remembers two register names of up to eight bytes and their
scoped package lookups, including misses. Keys use the exact bytes and length.
Longer names use the ordinary lookup. The next selection starts empty,
so CPU, dialect or package changes cannot inherit a previous result.

The selector groups register projections by source prefix. The ordered
input list still controls when each source runs, including validation of
malformed fields, register classes and mask mappings.

The [runtime model](../crates/opforge-vm/src/runtime_model_core.rs) looks up
the selected program and `execute_encoding_program` runs its bytecode.

For relocation decisions the assembler first looks for a potential target.
When a target is possible, the absolute-value proof still considers the
whole expression, including section differences and typed values.
The [relocation check](../crates/opforge-asm/src/asmline_relocation.rs)
uses the same typed VM result for the absolute check and the target
section of a single operand. Position projections compare mapped output
sections. An instruction can use a size suffix where data treats the
same text as part of the name. Children, assignments and subsequent
queries resolve against the current address and live symbol state.

### 4.12 Final output emission

The [host engine](../crates/opforge-engine/src/lib.rs) owns destination
selection, file creation and error reporting. The [output components](../crates/opforge-vm/src/output_components.rs)
plan and encode artifacts. A binary include can lend immutable bytes from
the [resource cache](../crates/opforge-asm/src/binary_resources.rs) to
the current line. File acquisition, span checks and dependencies still follow
source activity.

After the last assembly pass, the [engine](../crates/opforge-engine/src/lib.rs)
remaps diagnostics to physical sources and retains requested dependency
paths. It then releases the cached input bytes and prepared parses before
allocating output payloads. Direct calls to the assembler’s pass methods
still support inspecting the source map or retrying failed output.

The temporary [image](../crates/opforge-types/src/image.rs) stores short
writes as address and value pairs. A contiguous append of at least 8 KiB
stores the bytes directly with one in-memory record giving its position,
address and length. Reads merge both kinds of writes in their original order.
The last write to any address wins. The backing file remains private to one
assembly and all output formats retain their existing layouts.

During pass two a fixed buffer groups adjacent writes and flushes before
gaps or overlaps. For raw output, `binary_payload` starts with the fill
byte and applies both forms of write directly to the destination buffer.

When a listing is requested, the footer receives the entries and any Hunk
addend adjustments. With listings disabled, the engine still checks the
backing file before reporting source and subsequent output errors.
[Hunk encoding](../crates/opforge-vm/src/output_hunk.rs) uses section
addends and relocation records independently of the placed flat bytes.
The emitter borrows initialized bytes from each source section. The linker
owns its patched bytes. Public Hunk inputs own their byte vectors.

## 5. How Rust Coordinates the Different VMs

## 5.1 The execution model is the central coordinator

The core runtime coordinator is `HierarchyExecutionModel`, backed by `RuntimeModelCore`.

Load paths:

- load from registry: [`crates/opforge-vm/src/vm_core.rs#L27-L34`](../crates/opforge-vm/src/vm_core.rs#L27-L34)
- load from package bytes: [`crates/opforge-vm/src/vm_core.rs#L36-L44`](../crates/opforge-vm/src/vm_core.rs#L36-L44)
- build `RuntimeModelCore` from registry/package data: [`crates/opforge-vm/src/runtime_model_core.rs`](../crates/opforge-vm/src/runtime_model_core.rs)

This is where opForge turns registry/package data into runtime tables:

- token policies,
- tokenizer VM programs,
- parser contracts,
- parser VM programs,
- expression contracts,
- expression-parser contracts,
- encode tables and selectors.

## 5.2 Owner precedence is explicit

When Rust resolves runtime-owned data, it uses this lookup order:

1. dialect
2. cpu
3. family

In the [runtime model](../crates/opforge-vm/src/runtime_model_core.rs),
`scoped_owner_lookup_order` supplies precedence for token policies,
tokenizer programs, parser contracts, parser programs, expression contracts
and encode programs. Program names use ASCII lowercase keys. Lookup can
borrow already normalized names. An entry with the wrong program kind must
produce its own error before lookup can consider a lower-priority owner.

## 5.3 Contracts are enforced, not treated as hints

Compatibility checks are hard checks, not soft preferences:

- tokenizer VM compatibility: [`crates/opforge-vm/src/runtime_model_core.rs`](../crates/opforge-vm/src/runtime_model_core.rs)
- parser contract compatibility: [`crates/opforge-vm/src/runtime_model_core.rs`](../crates/opforge-vm/src/runtime_model_core.rs)
- expression parser contract compatibility: [`crates/opforge-vm/src/runtime_model_core.rs`](../crates/opforge-vm/src/runtime_model_core.rs)

This is why the VM path feels coordinated rather than ad hoc: Rust is the traffic controller, but it refuses to drive with malformed runtime metadata.

## 6. VM Instruction Sets

This section is the compact reference for each VM or VM-like program format currently involved in the assembler path.

### 6.1 Tokenizer VM (`TKVM`)

Definition: [`crates/opforge-package/src/package.rs#L194-L245`](../crates/opforge-package/src/package.rs#L194-L245)  
Executor: [`crates/opforge-vm/src/runtime_model_core.rs`](../crates/opforge-vm/src/runtime_model_core.rs)

| Opcode | Name | Meaning |
|---|---|---|
| `0x00` | `End` | Stop tokenization successfully. |
| `0x01` | `ReadChar` | Load the current source byte at the cursor. |
| `0x02` | `Advance` | Move the cursor forward by one byte. |
| `0x03` | `StartLexeme` | Reset lexeme capture and record the current start offset. |
| `0x04` | `PushChar` | Append the current byte to the lexeme buffer. |
| `0x05` | `EmitToken` | Build and emit one token from the current lexeme. |
| `0x06` | `SetState` | Jump to another tokenizer state table entry. |
| `0x07` | `Jump` | Unconditional jump by bytecode offset. |
| `0x08` | `JumpIfEol` | Jump if the cursor is at end-of-line. |
| `0x09` | `JumpIfByteEq` | Jump if the current byte equals the given literal byte. |
| `0x0A` | `JumpIfClass` | Jump if the current byte matches a tokenizer character class. |
| `0x0B` | `Fail` | Abort tokenization with a runtime error. |
| `0x0C` | `EmitDiag` | Emit a tokenizer diagnostic slot and fail deterministically. |
| `0x0D` | `DelegateCore` | Reserved escape hatch; forbidden in authoritative VM tokenizer mode. |
| `0x0E` | `ScanCoreToken` | Reserved core bridge; not used by canonical package tokenization. |
| `0x0F` | `ScanIdentifier` | Scan an identifier using package token policy. |
| `0x10` | `ScanNumber` | Scan a permissive number spelling. |
| `0x11` | `ScanString` | Scan and decode a quoted string. |
| `0x12` | `ScanSymbol` | Scan operators and punctuation. |
| `0x13` | `NormalizeNumbers` | Annotate checked u64 values using inline radix rules. |
| `0x14` | `ComposeNames` | Annotate binary composed-name recipes using inline placeholder policy. |

Canonical programs choose the scanner operations, then normalize numeric tokens
and compile composed-name recipes before ending. Shared primitives execute the
selected grammar; the binary writer consumes metadata rather than recognizing
literal or composed-name spelling. See the [single-line ABI](opForge-m68000-tokenizer-vm-single-line-buffer-abi-spec-v0_1.md)
for operands, deferred errors and native metadata layout. Raw call/string
substitution and native expression compilation remain part of the
[active boundary correction](plans/compact-frontend-vm-boundary.md).

### 6.2 Parser VM (`PRVM`)

Definition: [`crates/opforge-package/src/package.rs`](../crates/opforge-package/src/package.rs)
Dispatcher: [`crates/opforge-vm/src/execution_model/parser_vm.rs`](../crates/opforge-vm/src/execution_model/parser_vm.rs)
Executor: [`crates/opforge-vm/src/execution_model/statement_parser_vm.rs`](../crates/opforge-vm/src/execution_model/statement_parser_vm.rs)

PRVM v1 is the single package contract for statement and packed parser entries.
Regenerate external native packages with the matching host producer. BS41
identifies the prepared layout. Native call frames carry the entry, call mode
and buffer extents. Statement diagnostics use the version-independent
`parser.opasm.*` namespace.

| Opcode | Name | Meaning |
|---|---|---|
| `0x00` | `End` | Finish and return the AST produced so far. |
| `0x01` | `Jump` | Unconditional bytecode jump. |
| `0x02` | `JumpIfTrue` | Jump if the top boolean value is true. |
| `0x03` | `JumpIfFalse` | Jump if the top boolean value is false. |
| `0x04` | `Checkpoint` | Save cursor, builder, and value-stack state. |
| `0x05` | `Rollback` | Restore the last checkpoint. |
| `0x06` | `Commit` | Drop the last checkpoint. |
| `0x10`-`0x15` | Peek predicates | Inspect token kind, identifiers, operators, end-of-line, assignments, and `*=`. |
| `0x20`-`0x22` | Consume operations | Advance or consume expected token/operator shapes. |
| `0x30`-`0x33` | Load operations | Push identifier/span/token/inline text values. |
| `0x40`-`0x42` | Parser helpers | Parse optional labels, scan operand boundaries, and enforce no trailing tokens. |
| `0x50` | `ParseOperandExprRange` | Enter the typed expression-parser sub-contract for an operand range. |
| `0x60`-`0x66` | AST builders | Build statements, dot mnemonics, operands, and assignments. |
| `0x70`-`0x72` | Diagnostics | Emit parser diagnostics, emit if no result, or fail deterministically. |

The default parser VM program handles empty lines, assignments, `*=`/`.org`, dot mnemonics and data directives, and ordinary instruction statements. Some out-of-scope directive families still route through the explicit Rust fallback boundary until later parser work migrates them.

### 6.3 Expression Parser VM (`EXVM`)

Definition: [`crates/opforge-package/src/package.rs#L297-L360`](../crates/opforge-package/src/package.rs#L297-L360)  
Rollout and use in assembler path: [`crates/opforge-vm/src/vm_opcore.rs`](../crates/opforge-vm/src/vm_opcore.rs)

| Opcode | Name | Meaning |
|---|---|---|
| `0x00` | `End` | End the expression-parser VM program. |
| `0x01` | `ParseExpression` | Parse one expression from the provided token slice. |
| `0x02` | `EmitDiag` | Emit an expression-parser diagnostic. |
| `0x03` | `Fail` | Abort expression parsing. |
| `0x04` | Reserved | Retired. Rejected as an invalid `EXVM` opcode. |

In the current codebase, this VM is a small bytecode-controlled expression-parser
entrypoint around strict `EXVM` expression parsing: the default program is
`ParseExpression, End`, and the interpreter enforces token, step, and
output-stack budgets. There is no `DelegateCore` parser opcode in the active
`EXVM` surface. Compatibility behavior is limited to explicit out-of-scope value
nodes so existing call/placeholder workflows can be identified consistently;
covered grammar does not silently fall back to host parsing.

The covered `EXVM` grammar is operand-shape-free expression syntax: literals, symbols, grouping, unary and binary operators, ternaries, ranges, lists, struct literals, member access, and index access. CPU-family operand wrappers such as immediates, m68k tuple/postincrement/predecrement forms, register pairs, bitfield suffixes, and long-indirect bracket forms remain owned by PRVM/opasm operand handling. Calls and placeholders are current parser compatibility behavior, but they are not part of the covered `EXVM` grammar for the active expression-VM implementation plan; strict execution reports deterministic unsupported diagnostics for those value nodes instead of classifying them as covered grammar.

### 6.4 Portable Expression Evaluator VM (`EXPR`)

[`ExprVmOpcode`](../crates/opforge-core/src/expr_vm.rs#L17) defines the operations.
[`eval_portable_expr_program`](../crates/opforge-core/src/expr_vm.rs#L854) and
[`eval_portable_expr_typed_program`](../crates/opforge-core/src/expr_vm.rs#L862) both use the
[`eval_portable_expr_program_internal`](../crates/opforge-core/src/expr_vm.rs#L1109) execution loop.

The active assembler-default evaluator path is `EXPR_VM_OPCODE_VERSION_V1`.
`EXPR v1` is the current evaluator contract for the covered authoritative
parser/evaluator path.

| Opcode | Name | Meaning |
|---|---|---|
| `0x00` | `End` | Stop evaluation. The stack must contain exactly one value. |
| `0x01` | `EmitDiag` | Emit a deterministic evaluator diagnostic. Reserved in the current authoritative path. |
| `0x02` | `Fail` | Abort evaluation. Reserved in the current authoritative path. |
| `0x10` | `PushLiteral` | Push an immediate 64-bit literal. |
| `0x11` | `PushCurrentAddress` | Push the assembler current-address value (`$`). |
| `0x12` | `PushSymbol` | Resolve and push one typed symbol value. |
| `0x13` | `PushStringLiteral` | Push a string literal that may later reduce through the host callback. |
| `0x20` | `ApplyUnary` | Apply a unary operator to the top stack value after scalar reduction if needed. |
| `0x21` | `ApplyBinary` | Apply a binary operator to the top two stack values after scalar reduction if needed. |
| `0x22` | `SelectTernary` | Implement `cond ? then : else` with scalar condition reduction. |
| `0x30` | `PushRegisterRef` | Push a register reference placeholder. Not yet part of the current authoritative assembler eval path. |
| `0x31` | `PushPlaceholder` | Push a placeholder value node. |
| `0x40` | `WrapImmediate` | Wrap the top value as an immediate-expression wrapper. |
| `0x41` | `WrapIndirect` | Wrap the top value as an indirect-expression wrapper. |
| `0x42` | `WrapIndirectLong` | Wrap the top value as a long-indirect-expression wrapper. |
| `0x50` | `BuildTuple` | Build a tuple value from stack items. |
| `0x51` | `BuildList` | Build a list value from stack items. |
| `0x52` | `BuildRange` | Build a range value from stack items plus encoded flags. |
| `0x53` | `BuildStructLiteral` | Build a typed struct-instance value. |
| `0x60` | `GetMember` | Read a typed member from a record, struct type or struct instance, preserving provenance. |
| `0x61` | `IndexValue` | Select a complete list item or range value, retaining record members and provenance. |
| `0x62` | `CallBuiltin` | Call a builtin helper. Not yet part of the current authoritative assembler eval path. |
| `0x70` | `RequireScalar` | Enforce the explicit scalar boundary for scalar-only callers. |

Unary sub-opcodes:

- `0`: plus
- `1`: minus
- `2`: bitwise not
- `3`: logical not
- `4`: high byte
- `5`: low byte

Binary sub-opcodes:

- `0`: multiply
- `1`: divide
- `2`: modulo
- `3`: power
- `4`: shift left
- `5`: shift right
- `6`: add
- `7`: subtract
- `8`: equal
- `9`: not equal
- `10`: greater-or-equal
- `11`: greater-than
- `12`: less-or-equal
- `13`: less-than
- `14`: bitwise and
- `15`: bitwise or
- `16`: bitwise xor
- `17`: logical and
- `18`: logical or
- `19`: logical xor

`EXPR v1` can carry typed values such as integers, strings, transparent
wrappers, tuples, lists, ranges, struct types, struct instances, and
placeholders. Scalar callers compile through the explicit `RequireScalar`
boundary, while shape-preserving callers can evaluate directly to a structural
result.

The [runtime model](../crates/opforge-vm/src/runtime_model_core.rs)
resolves the expression opcode version and budgets together in
`resolve_expr_settings`. The [evaluator](../crates/opforge-vm/src/vm_opcore.rs)
uses these settings for the current operation. Program bytes, stack depth,
symbol references and evaluation steps remain bounded. The public
`resolve_expr_budgets` method still checks the opcode version.

For scoped repetitions, the assembler captures immutable typed iteration
records and resolves qualified names at scope close. Shared `EXPR v1` evaluates
index/member selection, scalar projection and arithmetic over those values,
preserving section provenance.

### 6.5 Encode Bytecode VM

Definition: [`crates/opforge-vm/src/bytecode.rs#L6-L56`](../crates/opforge-vm/src/bytecode.rs#L6-L56)  
Used from candidate/program execution: [`crates/opforge-vm/src/runtime_model_core.rs`](../crates/opforge-vm/src/runtime_model_core.rs)

This is the simplest VM in the stack. It is not a parser or evaluator. It just assembles output bytes from an opcode template plus resolved operand byte slices.

| Opcode | Name | Meaning |
|---|---|---|
| `0x01` | `OP_EMIT_U8` | Emit one literal byte into the result. |
| `0x02` | `OP_EMIT_OPERAND` | Splice in one operand byte sequence by index. |
| `0xFF` | `OP_END` | Finish byte emission. |

This is the format used by helpers like:

- generic compile helpers in [`crates/opforge-vm/src/builder.rs`](../crates/opforge-vm/src/builder.rs)
- Intel 8080/Z80 mode compilers in [`crates/opforge-vm/src/intel8080_vm.rs#L20-L64`](../crates/opforge-vm/src/intel8080_vm.rs#L20-L64)

Conceptually, selector logic chooses a mode key, and this bytecode is the final "emit these opcode bytes and these operand bytes" template.

### 6.6 Native 6502 Harness Request Surface

This is not the default file-to-artifact path, but it is another VM-facing surface worth knowing about.

The native 6502 harness defines a request set in [`crates/opforge-vm/src/native6502.rs#L157-L188`](../crates/opforge-vm/src/native6502.rs#L157-L188):

- `Init`
- `LoadPackage`
- `SetPipeline`
- `TokenizeLine`
- `ParseLine`
- `EncodeInstruction`
- `LastError`

This file is better understood as an ABI/control surface around the same runtime model than as another parser opcode VM.

## 7. Mental Model to Keep

If you only remember one thing, remember this:

> Rust owns the build session. The VMs own specific line-level contracts.

That is why the codebase has both:

- strong host orchestration files like `opforge-engine` and `opforge-asm`, and
- narrow VM files for tokenization, statement parsing, expression work, and encoding.

The current design is a layered system:

- host for file/module/pass/output coordination,
- VM contracts for deterministic language and encoding hot paths,
- registry/package metadata to decide which VM assets apply to the active dialect/cpu/family.

## 8. Practical Reading Order

1. Submit an assembly request in [`run_one`](../crates/opforge-cli-core/src/run.rs).
2. Prepare the session in [`prepare_session`](../crates/opforge-engine/src/lib.rs).
3. Resolve dependencies in [`load_module_graph_contextual`](../crates/opforge-engine/src/source_graph.rs).
4. Run the prepared session in [`run_assembly_with_prepared`](../crates/opforge-engine/src/lib.rs).
5. Walk and stabilize layout in [`run_first_pass`](../crates/opforge-asm/src/engine.rs).
6. Look up or parse a source line in [`parse_runtime_line`](../crates/opforge-asm/src/line.rs).
7. Tokenize a statement in [`tokenize_parser_tokens_with_model`](../crates/opforge-vm/src/vm_opasm_parse.rs).
8. Run the parser program in [`parse_line_with_parser_vm`](../crates/opforge-vm/src/execution_model/parser_vm.rs).
9. Evaluate an expression in [`evaluate_expression_for_assembler`](../crates/opforge-vm/src/vm_opcore.rs).
10. Route a source instruction in [`encode_source_instruction_from_exprs_with_effects`](../crates/opforge-vm/src/execution_model/encoding_bridge.rs).
11. Find applicable package candidates in [`select_candidates_from_package_shape`](../crates/opforge-vm/src/execution_model/selector_bridge.rs).
12. Evaluate a selector in [`selector_to_candidate`](../crates/opforge-vm/src/execution_model/selector_encoding.rs).
13. Run the selected encoding program in [`execute_encoding_program`](../crates/opforge-vm/src/runtime_model_core.rs).
14. Build a raw binary in [`binary_payload`](../crates/opforge-types/src/image.rs).
15. Build a Hunk executable in [`build_hunk_payload`](../crates/opforge-vm/src/output_hunk.rs).
