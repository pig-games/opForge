# 9. Follow tokens into a statement

[Course](README.md) · [Previous: packages](08-packages.md) · [Next: expressions](10-expression-vms.md)

**Outcome:** distinguish lexical recognition, statement structure and expression
handoff. **18 minutes:** 3 recap, 6 reading, 6 tracing, 3 checking.

## Recap — 3 minutes

Write `lda #COUNT` and `.word worker.entry` on separate lines. The tokenizer
classifies their surface items; it does not choose final target opcode bytes.
Spelling and spans may still be needed for substitutions and diagnostics.

## Read — 6 minutes

1. [Assembler VM facade](../../../crates/opforge-vm/src/vm_opasm.rs),
   `tokenize_statement_line_with_model` and
   `parse_statement_line_with_model_and_expr_handler` (about 40 lines combined).
   List their inputs and returned tuple members.
2. [Tokenizer bridge](../../../crates/opforge-vm/src/execution_model/tokenizer_bridge.rs),
   `tokenize_portable_statement_vm_authoritative` (about 40 lines).
   Find pipeline resolution, token policy and the lexical context.
3. [Parser entry](../../../crates/opforge-vm/src/execution_model/parser_vm.rs),
   `parse_line_with_parser_vm` (about 45 lines). Separate contract checking
   from the actual statement parser call and its request kind.

## Trace — 6 minutes

Draw three records for `lda #COUNT`: source line + CPU context; tokens with
spans; statement AST with an immediate expression. Underline which items must
survive long enough to produce a useful diagnostic.

For `.word worker.entry`, predict whether parsing alone can know the final
address. Connect your answer to lesson 7. The parser recognizes structure;
the active scope, symbol state and placement determine value meaning later.

Return to lesson 3's request trace. Expression processing is an explicit handoff,
so a statement parser can call another processor instead of being one monolithic
“parse everything” function.

## Check — 3 minutes

1. Does a mnemonic token ID encode its target opcode?
2. What useful information exists besides the returned AST?
3. Do the host parser's version checks imply native executor version dispatch?

<details><summary>Check your reasoning</summary>

1. No. A normalized lexical/semantic identity is distinct from target instruction
   encoding. Encoding selection still uses operands and the active target.
2. End span/token text and token spans support source-aware errors. The facade
   explicitly returns more than a bare statement.
3. No. Host admission/contract checking and native execution are different
   boundaries. Native executors assume their compiled current VM contracts.

</details>

**Deliverable:** a source → token → AST sketch with one unresolved address marked.
Use [packages and VMs](../packages-and-vms.md) if the VM names blur together.
