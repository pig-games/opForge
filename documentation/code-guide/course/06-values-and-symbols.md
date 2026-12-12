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
   from `ModuleParameters` through `StructInstance`. Note `Scalar`,
   `RelocatableScalar`, `Record`, `Range`
   and nested `Values` before looking at methods.
2. [Symbols](../../../crates/opforge-types/src/symbol.rs),
   `SymbolVisibility`, `SymbolKind`, `Symbol` and `Symbol::kind`,
   from `SymbolVisibility` through `Symbol::kind`. Read the actual stored fields
   and what `rw` determines.
3. [Internal assembler](../../../crates/opforge-asm/src/engine.rs),
   `Assembler` fields, from `pub struct Assembler` through
   `typed_value_observations`. Find `symbols`,
   `symbol_relocations`, `scalar_value_symbols` and `typed_value_observations`.

## Trace — 6 minutes

Make a table for three conceptual values:

| Concept | Information you must preserve |
|---|---|
| Absolute integer 3 | Numeric value. No section relationship implied |
| Address relative to a section | Numeric component plus section provenance |
| Name `entry` | Name, module/visibility and resolution context, plus its value |

The first may use `AsmValue::Scalar`. The second can use
`AsmValue::RelocatableScalar` with `ScalarProvenance::Section`. This comparison
explains the available representation. Do not assume every source expression
travels through precisely that enum variant at every intermediate step.

Inspect `Symbol::kind`: it distinguishes writable variables from labels using
`rw`. It does not inspect a typed value or prove that every stored `val: u32` is
a simple final address. The internal assembler's additional typed/scalar and
relocation maps are evidence that the symbol entry alone is not the whole model.

For the course source, predict `COUNT = 3`, `entry = $0800`, instruction addresses
`$0800`, `$0802`, `$0805`, and next address `$0806`. Keep numeric predictions
separate from the question of which metadata certifies their meaning.
Layout and stability come next. A forward name can exist before its final value.

## Check — 3 minutes

1. Can two equal numeric values have different relocation meaning?
2. Does `Symbol::kind` distinguish every constant/value/address category?
3. Why does the assembler retain typed observations beside its symbol table?

<details><summary>Check your reasoning</summary>

1. Yes. A section-related value and an absolute scalar may contain the same number
   while requiring different relocation treatment.
2. No. Its implementation only branches on `rw` into Variable or Label.
3. Compound values, scalar semantics, relocation and replay/stability information
   exceed the small symbol record. The named fields show separate responsibilities.
   their detailed update rules require following their uses.

</details>

**Deliverable:** the three-row representation table and predicted address sequence,
with one sentence explaining why integer equality is insufficient for relocation.
Check the widths explicitly: immediate LDA uses 2 bytes, absolute STA uses 3,
and RTS uses 1. Adding `2 + 3 + 1` explains the `$0806` next address.
Optional reference: [Rust representations and lifetimes](../rust.md#recognize-the-state-crossing-each-boundary).

## Optional chapter — Scalar projection deliberately loses information

Allow **about 10 optional minutes**, outside the 18-minute core lesson.

A rich value sometimes needs to supply a plain integer to a consumer. That
conversion is useful, but the result cannot stand in for the original value's
meaning. Equal integers may have come from different representations, and
information discarded by the conversion cannot later be reconstructed from the
number alone.

Inspect
[`AsmValue::as_scalar`](../../../crates/opforge-types/src/asm_value.rs).
It extracts the numeric component from both `Scalar` and `RelocatableScalar`,
and recursively uses a record's scalar member. Other variants return `None`.
This is a projection: it answers whether a numeric view is available. It does
not certify that the original value was absolute, that record fields were absent,
or that a relocation relationship can be ignored. A caller needing provenance
must retain or inspect the richer representation as well.

The range constructor,
[`AsmValue::try_range`](../../../crates/opforge-types/src/asm_value.rs),
shows another reason to preserve structure. It stores start, end and step rather
than eagerly creating every element. It rejects zero steps, checks direction,
and normalizes an inclusive endpoint with checked arithmetic. The representation
therefore carries both compact iteration state and validated constraints. A
single integer could express neither.

These designs let shared code offer focused views without forcing every consumer
to understand every value variant. The responsibility shifts to the caller to
choose the view appropriate to its operation. Emitting a number and tracking a
section relationship need different information even when both begin with the
same value.

For further exploration, does `as_scalar() == Some(3)` prove that a value equals
`AsmValue::Scalar(3)`?

<details><summary>Hinted answer</summary>

No. A relocatable scalar with numeric component 3, or a record whose scalar
member projects to 3, also satisfies that observation. Projection equality is
weaker than equality of the complete typed values.

</details>
