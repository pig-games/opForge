# 6. Keep values, addresses and names distinct

[Course](README.md) · [Previous: shared language](05-shared-language.md) · [Next: layout](07-layout-and-reachability.md)

**Outcome:** explain why a number, an address-bearing value and a symbol record
need different representations. **18 minutes:** 3 recap, 6 reading, 6 tracing,
3 checking.

## Recap — 3 minutes

In the 6502 source, `COUNT` evaluates to 3 and `entry` begins at `$0800`.
Both can appear in expressions. That does not make every integer an address,
nor make a symbol-table field a complete description of expression semantics.

## Read — 6 minutes

1. [Shared values](../../../crates/opforge-types/src/asm_value.rs),
   `ModuleParameters`, `ScalarProvenance`, `AsmValue` and struct representations,
   approximately 8–59. Note `Scalar`, `RelocatableScalar`, `Record`, `Range`
   and nested `Values` before looking at methods.
2. [Symbols](../../../crates/opforge-types/src/symbol.rs),
   `SymbolVisibility`, `SymbolKind`, `Symbol` and `Symbol::kind`, approximately
   13–47. Read the actual stored fields and what `rw` determines.
3. [Internal assembler](../../../crates/opforge-asm/src/engine.rs),
   `Assembler` fields, approximately 53–106. Find `symbols`,
   `symbol_relocations`, `scalar_value_symbols` and `typed_value_observations`.

## Trace — 6 minutes

Make a table for three conceptual values:

| Concept | Information you must preserve |
|---|---|
| Absolute integer 3 | Numeric value; no section relationship implied |
| Address relative to a section | Numeric component plus section provenance |
| Name `entry` | Name, module/visibility and resolution context, plus its value |

The first may use `AsmValue::Scalar`; the second can use
`AsmValue::RelocatableScalar` with `ScalarProvenance::Section`. This comparison
explains the available representation; do not assume every source expression
travels through precisely that enum variant at every intermediate step.

Inspect `Symbol::kind`: it distinguishes writable variables from labels using
`rw`. It does not inspect a typed value or prove that every stored `val: u32` is
a simple final address. The internal assembler's additional typed/scalar and
relocation maps are evidence that the symbol entry alone is not the whole model.

For the course source, predict `COUNT = 3`, `entry = $0800`, instruction addresses
`$0800`, `$0802`, `$0805`, and next address `$0806`. Keep numeric predictions
separate from the question of which metadata certifies their meaning.
Layout and stability come next; a forward name can exist before its final value.

## Check — 3 minutes

1. Can two equal numeric values have different relocation meaning?
2. Does `Symbol::kind` distinguish every constant/value/address category?
3. Why does the assembler retain typed observations beside its symbol table?

<details><summary>Check your reasoning</summary>

1. Yes. A section-related value and an absolute scalar may contain the same number
   while requiring different relocation treatment.
2. No. Its implementation only branches on `rw` into Variable or Label.
3. Compound values, scalar semantics, relocation and replay/stability information
   exceed the small symbol record. The named fields show separate responsibilities;
   their detailed update rules require following their uses.

</details>

**Deliverable:** the three-row representation table and predicted address sequence,
with one sentence explaining why integer equality is insufficient for relocation.
Optional reference: [Rust representations and lifetimes](../rust.md#recognize-the-state-crossing-each-boundary).
