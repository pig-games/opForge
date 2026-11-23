# 11. Follow bytes and effects out of instruction execution

[Course](README.md) · [Previous: expressions](10-expression-vms.md) · [Next: outputs](12-rust-outputs.md)

**Outcome:** explain why an instruction result carries more than bytes, and
recognize a package route without generalizing it to every family.
**18 minutes:** 3 recap, 6 reading, 6 tracing, 3 checking.

## Recap — 3 minutes

`lda #COUNT` can become concrete bytes once `COUNT` is known. An address-bearing
instruction may also need placement or loader relocation information. Both are
instruction results; a byte vector alone cannot express every obligation.

## Read — 6 minutes

1. [VM result type](../../../crates/opforge-vm/src/runtime_model_types.rs),
   `VmInstructionEffects` at the top of the file (about 15 lines).
2. [VM facade](../../../crates/opforge-vm/src/vm_opasm.rs),
   `encode_instruction_from_exprs_with_effects` (about 23 lines).
   Identify its input context and optional bytes/effects result.
3. [Instruction processing](../../../crates/opforge-asm/src/asmline_instruction.rs),
   `try_encode_instruction_via_package_before_family_callbacks`, through
   `self.bytes.extend_from_slice(&bytes)` (about 90 lines).
   Read this one method, not the surrounding encoding implementations.

## Trace — 6 minutes

Draw the success path: resolve active pipeline → check route policy → encode
with effects → validate output span → record relocation evidence/fixups → append
bytes. Circle the checks that can still reject a successful VM byte result.

This method is gated by family policy. It is a convenient concrete route to
study, not proof that the 6502 lesson source takes this exact pre-callback path.
Compare the short entry of `process_instruction_ast` only if you finish early;
build features and prepared routes also affect dispatch.

For an address-bearing operand, mark two offsets: the field's offset within the
instruction and the instruction's start within the current section. Explain why
adding them needs an overflow check and an active section.

## Check — 3 minutes

1. What is the difference between `Ok(None)` and emitted bytes in this route?
2. Is receiving bytes sufficient to accept an instruction result?
3. Should a generic assembler method acquire a special case for a new CPU mnemonic?

<details><summary>Check your reasoning</summary>

1. `None` offers no result on this route; another allowed path may handle it.
   A result with bytes/effects proceeds through validation and recording.
2. No. Span limits and supported fixup width/kind, offsets and section context
   still matter. The method can reject malformed or unsupported effects.
3. No. Target semantics belong to family/package definitions and their
   specialized implementation boundaries. Shared result consumption stays generic.

</details>

**Deliverable:** the success path with one byte result and one fixup obligation.
Your next lesson follows the assembled state into files.
