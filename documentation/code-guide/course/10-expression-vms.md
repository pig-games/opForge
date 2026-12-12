# 10. Distinguish expression grammar from evaluation

[Course](README.md) · [Previous: parser](09-tokenizer-and-parser.md) · [Next: encoding](11-instruction-execution.md)

**Outcome:** explain the two contracts behind “expression VM” and trace a small
value program. **18 minutes:** 3 recap, 6 reading, 6 tracing, 3 checking.

## Recap — 3 minutes

The source expression `1+2` has syntax, an evaluation procedure and a resulting
value. Those are three representations. `COUNT` names the resulting definition;
it does not make source parsing the same operation as symbol lookup.

## Read — 6 minutes

1. [Shared grammar](../../../crates/opforge-vm/src/vm_opcore.rs),
   `EXVM_DEFAULT_PROGRAM` and `expression_parser_program` with their comment
   (about 12 lines). Do not read the whole grammar builder yet.
2. [Expression value VM](../../../crates/opforge-core/src/expr_vm.rs),
   `ExprVmOpcode` (about 30 lines), then
   `compile_core_expr_to_portable_program` and its versioned helper (about 30).
   Notice that this adapter starts from an `Expr` AST.
3. In the same file, `eval_portable_expr_program` and
   `eval_portable_expr_typed_program` (about 26 lines). Identify the context,
   budgets and typed-versus-scalar result handling.

## Trace — 6 minutes

Write a conceptual stack trace for `1+2`: push 1, push 2, apply add, require a
scalar, finish. This is a meaning trace, not a claim about exact byte offsets.
Label the boundary where parsing has already happened in the compiler adapter.

Now replace `2` with a reference to `worker.entry`. The evaluation context must
provide symbol information; a parsed program alone does not determine a final
absolute address. Keep address provenance distinct from scalar arithmetic.

Finally consider a list expression. Use the opcode names to identify a possible
construction operation and explain why requiring a scalar is a separate policy.
You need not reconstruct typed-value internals in this lesson.

## Check — 3 minutes

1. Is EXVM grammar execution identical to expression value execution?
2. Where does this AST compiler adapter emit scalar enforcement?
3. Why does evaluation need both a program and a context?

<details><summary>Check your reasoning</summary>

1. No. Grammar processing constructs expression structure/programs; the value VM
   evaluates them. Native EXVM consumes bound numeric tokens through its adapter.
2. Its helper calls `emit_require_scalar()` before `emit_end()`.
3. Symbols, current addresses and other contextual values are not all contained
   in the program. Budgets also bound execution resources.

</details>

**Deliverable:** two labeled boxes (grammar and value VM), plus your stack trace.
See [the value reference](../rust.md) for deeper typed-value reading later.

## Optional chapter — A typed result is more than an integer

Allow about 10 extra minutes; this is outside the core lesson.

A single evaluation interface can serve several consumers, but those consumers
need not accept the same value shapes. A data directive may require a scalar;
an iterable loop needs a collection; a record member lookup needs structure.
Flattening all of them into integers would lose meaning that later operations
still need. Even an address and an absolute integer with equal numeric values
may need different relocation treatment.

In [the expression VM](../../../crates/opforge-core/src/expr_vm.rs), compare
`PortableExprTypedProgram`, `PortableExprResultMode` and `PortableExprValue`.
The value enum includes integers, relocatable scalars, records, lists, ranges
and wrappers such as immediate/indirect values. `result_mode` distinguishes
scalar projection from shape-preserving evaluation. The typed evaluator executes
the program first, then applies scalar projection when requested. Projection
is a semantic policy, not merely removing a Rust enum tag.

Next inspect `PortableExprEvalContext`. Its basic lookup returns an integer,
while `lookup_symbol_value` can provide a typed value. The default implementation
wraps a numeric result as `Int`; an implementation needing richer meaning must
supply that meaning through the typed boundary. The interface also provides
current-address and finalization queries, because the same program may execute
under changing assembly context.

Check this against `expr_vm_shape_preserving_programs_evaluate_structural_values`
in the same file. Cover the first assertion. The test starts from an AST list
containing 1 and 2. Predict the outer value variant and both elements, then
compare with the assertion. This isolates compilation and evaluation from the
source parser. The subsequent `Point` case needs type information from the
context as well.

**Explore:** why might a context that implements only integer lookup be insufficient
for a symbol representing a list or section-related value?

<details><summary>Reasoning hint</summary>

The default typed lookup can only produce `Int`. It cannot reconstruct list
members or relocation provenance from the integer alone. Richer values must be
preserved by the relevant context and consumed under the correct result policy.

</details>
