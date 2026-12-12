# 5. Find the shared-language boundary

[Course](README.md) · [Previous: composition](04-source-composition.md) · [Next: values](06-values-and-symbols.md)

**Outcome:** follow a shared directive and show why an unknown dotted name never
reaches instruction encoding. **18 minutes:** 3 recap, 6 reading, 6 tracing,
3 checking.

## Recap — 3 minutes

In the 6502 source, classify `.org $0800`, `COUNT = 1+2` and `lda #COUNT`.
They cooperate in one assembly, but they do not all belong to the CPU encoder.
Shared language handling includes expressions, scopes, macros and directives.

## Read — 6 minutes

1. [Core services](../../../crates/opforge-core/src/services.rs),
   `TokenizedLine` through `process_module_item`, stopping at that function’s end.
   Observe the token collection, end span, parser call and processing result.
2. [Shared directive router](../../../crates/opforge-asm/src/asmline_directives.rs),
   `AsmLine::process_directive_ast`, stopping before `error_directive_ast`. Follow layout,
   metadata, scope and data routing before the final CPU runtime directive hook.
3. [Line processing](../../../crates/opforge-asm/src/line.rs),
   the tail of `process_ast_with_prepared`, from its call to
   `process_directive_ast` through instruction fallback.
   Locate the `mnemonic.starts_with('.')` guard immediately before the
   instruction fallback.

## Trace — 6 minutes

Draw separate paths for these three statement names:

```text
.org      → shared directive handling → layout effect
lda       → directive router returns NothingDone → instruction path
.mystery  → directive router returns NothingDone → unknown-directive error
```

For `.mystery`, the last arrow assumes no earlier macro/segment/shared construct
resolved the name. The important evidence is that unresolved dot-prefixed names
are rejected before `process_instruction_ast`.

Now consider `.byte COUNT`. Its expression and emitted bytes are shared data
processing. It must not call a 6502 operand parser merely because the current CPU
is 6502. For `lda #COUNT`, interpreting the instruction's operand form and
selecting the opcode are target responsibilities, studied later in the course.

The directive router does have an explicit CPU runtime directive hook. That
supports target configuration directives. It does not transfer `.org`, `.byte`
or `.word` ownership into instruction encoding. Read the order of routes before
making a broader claim from the hook's presence.

## Check — 3 minutes

1. When an unresolved `.mystery` returns `NothingDone`, is encoding attempted?
2. Does core's `parse_expression` select an LDA opcode?
3. Why is `NothingDone` different from an error here?

<details><summary>Check your reasoning</summary>

1. No. The dotted-name guard produces an unknown-directive failure first.
2. No. It constructs expression syntax through parser services. Target instruction
   encoding is a different responsibility.
3. It allows another eligible handler to try. For non-dotted instruction names,
   fallback can reach instruction processing. Dotted names have the explicit guard.

</details>

**Deliverable:** the three-path sketch with the guard underlined and its symbol/file
written beside it. See [Rust execution reference](../rust.md#follow-execution-through-the-two-major-pass-interfaces).

## Optional chapter — Declining a directive preserves routing authority

Allow **about 10 optional minutes**, outside the 18-minute core lesson.

A sequence of handlers is safe only if both its ordering and its stopping rules
are explicit. “I did not handle this” cannot mean “this is a valid instruction,”
because other shared constructs may still claim the name. Conversely, reporting
an error immediately for every unfamiliar name would prevent legitimate
instruction fallback.

In
[`AsmLine::process_directive_ast`](../../../crates/opforge-asm/src/asmline_directives.rs),
normalization first records whether the source name had a dot. Non-dotted names
usually return `NothingDone`, with explicit `DC.B`, `DC.W` and `DC.L` data aliases
handled here. Dotted names try layout, metadata, scope and data routes in order.
Each optional route can claim the request. Only the remaining names reach the
CPU runtime directive hook. Notice how the code makes common data behavior
shared even when a spelling resembles a target assembler's convention.

The final decision about instruction fallback belongs to
[`process_ast_with_prepared`](../../../crates/opforge-asm/src/line.rs).
Its dotted-name guard is therefore an authority boundary: a directive router's
decline cannot accidentally grant the instruction encoder permission to interpret
an unresolved `.name`. A CPU hook can recognize configuration directives without
becoming the owner of generic data emission or layout.

The tradeoff is that extending the language requires choosing the correct route
and understanding earlier handlers. A single catch-all encoder would be easier
to enter but would mix shared syntax with target meaning and make unknown names
sensitive to the selected CPU.

For further exploration, should adding a new `.word` implementation to a CPU
operand parser be considered a local target extension?

<details><summary>Hinted answer</summary>

No. `.word` is shared data processing. Keep its expressions and emitted data in
the shared route. Reserve target operand parsing for actual instructions.

</details>
