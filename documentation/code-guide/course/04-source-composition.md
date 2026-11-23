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
   `prepare_assembly_session`, approximately 1286–1354. Follow expansion,
   root identity, graph loading and returned retained state.
2. [Module graph](../../../crates/opforge-engine/src/source_graph.rs),
   `load_module_graph_contextual`, approximately 1287–1367. Identify the root
   source already supplied by the caller and construction of search roots.
3. [Import bridge](../../../crates/opforge-core/src/imports.rs),
   `implicit_qualifier` and `module_import_from_parser`, approximately 47–99.
   Follow qualifier, selected items, parameters and section maps.

## Trace — 6 minutes

Make a two-column comparison:

| `.include "constants.inc"` | `.use lesson.constants` |
|---|---|
| Composes source text in preprocessing/active source handling | Refers to a module and its import contract |
| Needs an origin for included lines | Needs module identity, visibility and name resolution |
| Does not itself create a module namespace | A bare import derives a qualifier from the final module-id segment |

For the import column, inspect `implicit_qualifier("lesson.constants")` mentally:
its result is `constants`. An explicit alias overrides that qualifier; selections
have additional rules visible in `module_import_from_parser`.

In the preparation sequence, circle both `expanded_lines` and `source_map`.
Explain why retaining only line text would lose the original filename/line for
an error. Root prepared text must not be reread and substituted, because that
would discard preprocessing results.

Binary inclusion is another boundary: `.incbin` acquisition is deferred to active
assembly; flat `expand_source_file()` output does not retain resource origins or
an owned reader. Do not assume a successful text expansion proves binary access.

Modules and declared blocks also participate in reachability. A label is not
itself a guarantee that an entire block will be retained. Defer the concrete
layout/pruning rules to [lesson 7](07-layout-and-reachability.md); module imports
and shared block machinery are not 6502-only features.

## Check — 3 minutes

1. Does `.include` mean “import this module's public symbols”?
2. What qualifier does bare `.use lesson.constants` derive?
3. Why retain source origins alongside expanded lines?

<details><summary>Check your reasoning</summary>

1. No. It composes source text; `.use` establishes a module import relationship.
2. `constants`, the last nonempty module-id segment. Explicit aliases and selected
   imports change the metadata; the bridge records those distinctions.
3. Expanded positions differ from physical source positions. Origins support
   diagnostic remapping and resource context, including included files.

</details>

**Deliverable:** the two-column comparison plus one example of a lost diagnostic
location if only expanded text survives. See [Rust preparation reference](../rust.md#follow-source-preparation-before-following-instructions).
