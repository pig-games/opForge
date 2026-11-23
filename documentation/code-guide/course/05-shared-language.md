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
   `tokenize_line` through `process_module_item`, approximately 11–58.
   Observe the token collection, end span, parser call and processing result.
2. [Shared directive router](../../../crates/opforge-asm/src/asmline_directives.rs),
   `AsmLine::process_directive_ast`, approximately 6–46. Follow layout,
   metadata, scope and data routing before the final CPU runtime directive hook.
3. [Line processing](../../../crates/opforge-asm/src/line.rs),
   the tail of `process_ast_with_prepared`, approximately 2680–2726.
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
is 6502. Contrast `lda #COUNT`: interpreting the instruction's operand form and
selecting the opcode are target responsibilities, studied later in the course.

The directive router does have an explicit CPU runtime directive hook. That
supports target configuration directives; it does not transfer `.org`, `.byte`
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
   fallback can reach instruction processing; dotted names have the explicit guard.

</details>

**Deliverable:** the three-path sketch with the guard underlined and its symbol/file
written beside it. See [Rust execution reference](../rust.md#follow-execution-through-the-two-major-pass-interfaces).
