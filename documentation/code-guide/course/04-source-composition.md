# 4. Separate included text from imported modules

[Course](README.md) · [Previous: dispatch](03-engine-dispatch.md) · [Next: shared language](05-shared-language.md)

**Outcome:** distinguish textual composition, module imports and prepared source
origins. **18 minutes:** 3 recap, 6 reading, 6 tracing, 3 checking.

## Recap — 3 minutes

Retrieve the 6502 lesson source. Imagine moving `COUNT = 1+2` into an included
file, then imagine obtaining a public constant from another module instead.
Those are two different language operations, even if both ultimately produce 3.

## Read — 6 minutes

1. [Engine preparation](../../../crates/opforge-engine/src/lib.rs),
   `prepare_assembly_session`, from entry through the first `load_graph` call.
   Skim the subsequent probe loop and returned state. Follow expansion,
   root identity, graph loading and returned retained state.
2. [Module graph](../../../crates/opforge-engine/src/source_graph.rs),
   `load_module_graph_contextual`, from entry through `build_module_index`.
   Identify the root
   source already supplied by the caller and construction of search roots.
3. [Import bridge](../../../crates/opforge-core/src/imports.rs),
   `implicit_qualifier` and `module_import_from_parser`, both complete functions.
   Follow qualifier, selected items, parameters and section maps.

## Trace — 6 minutes

Make a two-column comparison:

| `.include "constants.inc"` | `.use lesson.constants` |
|---|---|
| Composes source text in preprocessing/active source handling | Refers to a module and its import contract |
| Needs an origin for included lines | Needs module identity, visibility and name resolution |
| Does not itself create a module namespace | A bare import derives a qualifier from the final module-id segment |

For the import column, inspect `implicit_qualifier("lesson.constants")` mentally:
its result is `constants`. An explicit alias overrides that qualifier. Selections
have additional rules visible in `module_import_from_parser`.

In the preparation sequence, circle both `expanded_lines` and `source_map`.
Explain why retaining only line text would lose the original filename/line for
an error. For example, an error in line 2 of `constants.inc` must retain that
location even if inclusion places it at expanded line 5. Root prepared text must not be reread and substituted, because that
would discard preprocessing results.

The preparation probe can discover module acquisitions made by expanded templates.
When template seeds and an owned binary reader are available, it reloads the graph
until acquired sites stabilize, with a 64-attempt bound. This is separate from
later layout stabilization. A textual `.use` scan alone cannot explain this path.

Binary inclusion is another boundary: `.incbin` acquisition is deferred to active
assembly. Flat `expand_source_file()` output does not retain resource origins or
an owned reader. Do not assume a successful text expansion proves binary access.

Modules and declared blocks also participate in reachability. A label is not
itself a guarantee that an entire block will be retained. Defer the concrete
layout/pruning rules to [lesson 7](07-layout-and-reachability.md). Module imports
and shared block machinery are not 6502-only features.

## Check — 3 minutes

1. Does `.include` mean “import this module's public symbols”?
2. What qualifier does bare `.use lesson.constants` derive?
3. Why retain source origins alongside expanded lines?

<details><summary>Check your reasoning</summary>

1. No. It composes source text. `.use` establishes a module import relationship.
2. `constants`, the last nonempty module-id segment. Explicit aliases and selected
   imports change the metadata. The bridge records those distinctions.
3. Expanded positions differ from physical source positions. Origins support
   diagnostic remapping and resource context, including included files.

</details>

**Deliverable:** the two-column comparison plus one example of a lost diagnostic
location if only expanded text survives. See [Rust preparation reference](../rust.md#follow-source-preparation-before-following-instructions).

## Optional chapter — Import metadata preserves naming intent

Allow **about 10 optional minutes**, outside the 18-minute core lesson.

An import is more than a file-loading instruction. It records how names from a
module should become visible to another module. The parser recognizes syntax,
but later resolution needs a representation that preserves aliasing, selections
and source locations without requiring the original parser objects.

Follow
[`module_import_from_parser`](../../../crates/opforge-core/src/imports.rs).
It first converts selected items into shared import records. It then distinguishes
whether any selection exists, computes selected roots, and chooses a qualifier.
An explicit alias wins. Without one, the implicit qualifier is used only when
there is no selection. Direct items are retained only when no explicit alias is
present. These are deliberate distinctions in metadata, not interchangeable ways
of spelling the same lookup.

The conversion also carries spans into shared `SourceSpan` values. That matters
when a later name-resolution failure must point back to the import syntax rather
than to the definition of the missing symbol. Retaining parameters and section
maps likewise postpones interpretation without throwing away the user's intent.

Compare this with
[`prepare_assembly_session`](../../../crates/opforge-engine/src/lib.rs), which
hands already expanded root text and its origins to graph loading. Textual
composition and module naming meet during preparation, but retain different
contracts. Flattening everything into strings would simplify an intermediate
representation while making later namespace rules and diagnostics harder to
recover reliably.

For further exploration, should a selected import automatically get the final
module-id segment as its qualifier when no alias is present?

<details><summary>Hinted answer</summary>

Not according to this bridge: `has_selection` prevents that implicit qualifier.
Follow `items`, `selected_roots` and `qualifier` separately before predicting
resolution. The bridge records naming intent. It is not itself the complete
symbol resolver.

</details>
