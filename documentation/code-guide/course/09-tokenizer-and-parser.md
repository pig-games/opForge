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

## Optional chapter — Why normalized tokens still need source detail

Allow about 10 extra minutes; this is outside the core lesson.

Recognizing an instruction can benefit from a normalized identity: different
accepted spellings can resolve to the same meaning. That does not make the
original surface representation universally disposable. Diagnostics need to
point to a source span. Macro substitutions may need exact text rather than a
pretty-printed reconstruction of its semantic value. These consumers ask
different questions of the same input.

Inspect `Span`, `TokenKind`, `NumberLiteral` and `StringLiteral` in
[the core tokenizer](../../../crates/opforge-core/src/tokenizer.rs). Separate
location information from token payload. Then read `PortableToken` and the
first cases of `from_core_token` in
[the portable contract](../../../crates/opforge-vm/src/portable_contract.rs).
Numbers retain text and base; strings distinguish raw spelling from decoded
bytes. Converting a token to another representation therefore needs a deliberate
policy for each piece of information, not just a numeric kind conversion.

For example, two numeric spellings may denote the same integer while carrying
different source text. A consumer requesting a numeric value can treat them
alike; a consumer performing textual substitution cannot automatically do so.
A source span likewise identifies a location, not a permanent ownership right
to the underlying source buffer. Follow the owner before retaining a view.

**Explore:** could a formatter or textual macro substitution recover every
original spelling from an integer value and token kind alone?

<details><summary>Reasoning hint</summary>

No. Normalization can discard distinctions in spelling. Raw text, spans and
semantic values support different consumers. This explains the host contract;
it does not imply the native representation must retain every source string.

</details>

### Optional second trace — Follow a package rule through the parser

Allow another 5–10 minutes for this 68020 example.

Consider `CAS2.W D0:D1,D2:D3,(A0):(A1)` on 68020. Sketch the operands before
opening the [parser test](../../../crates/opforge-vm/src/operand_surface_vm/tests.rs)
`production_parser_uses_plan_for_pairs_and_preserves_wrapped_children`. Read
only its first loop. Each operand becomes a two-child `.pair` call. Both
children of the third pair retain their indirect wrappers.

Where did the colon rule come from? In [the family definition](../../../crates/opforge-families/src/m68k/module.rs),
`operand_source_forms` supplies one row per CAS2 operand. The package carries
these rows in OSFM. [The runtime model](../../../crates/opforge-vm/src/runtime_model_core.rs)
validates them in `from_chunks`. In [the execution model](../../../crates/opforge-vm/src/execution_model.rs),
the opening of `compile_operand_source_route` filters by active owner before
lowering a PRVM plan. This explains why a generic colon split would be wrong.
The rule depends on the instruction and operand position, and the parser must
preserve grouping for later validation. See [the operand contract](../../architecture/operand-source-forms.md)
for the corresponding native adapter.
