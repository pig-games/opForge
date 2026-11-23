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
