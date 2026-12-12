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

1. In the [6502 instruction table](../../../crates/opforge-families/src/mos6502/table.rs),
   read the first four LDA rows. Match Immediate, ZeroPage and Absolute with
   their opcodes. Then scan the three fields of
   [`VmInstructionEffects`](../../../crates/opforge-vm/src/runtime_model_types.rs).
2. In [instruction processing](../../../crates/opforge-asm/src/asmline_instruction.rs),
   find `try_encode_instruction_via_package_before_family_callbacks`. Read the
   family guard and the success arm from `validate_instruction_emit_span`
   through the byte append. The [rollout policy](../../../crates/opforge-vm/src/rollout.rs)
   enables this particular early route for `motorola68000`.
3. In [assembler tests](../../../crates/opforge-asm/src/tests.rs), find
   `linker_output_hunk_live_path_emits_reloc32_for_move_immediate_long_symbol`
   without the extra suffix. Read the source first and cover the assertions.

## Trace — 6 minutes

Start with the familiar 6502 line. Predict the opcode for `lda #COUNT` and
`lda COUNT` when `COUNT = 3`. Both operands contain 3. Only the first loads
that value directly. The second reads memory at address 3. Use the family rows
to explain why the first byte changes. Lesson 12 lets you test this prediction.

Now switch to the 68000 test. Its `code` section starts at `$2000`. The first
instruction is `MOVE.L #target,D1` (two opcode bytes and a four-byte field),
followed by a two-byte `RTS` and the target byte. Mark three different numbers
on paper before looking at the assertions.

- Where in the section does the field to patch begin?
- Where in the section is `target`?
- What address does that imply at the stated placement?

The Hunk loader needs to apply the actual load base later. Compare your numbers
with the field bytes, relocation offset and HUNK_RELOC32 check. In the consumer,
find the checked addition that turns a field offset within an instruction into
one within the section. With an instruction at offset zero these offsets happen
to agree.

## Check — 3 minutes

1. Which number belongs in the relocation record and which in the field?
2. Is receiving bytes sufficient to accept an instruction result?
3. Should a generic assembler method acquire a special case for a new CPU mnemonic?

<details><summary>Check your reasoning</summary>

1. The patch site is offset 2. The field stores the target offset 8 as
   `00 00 00 08`. Its placed address is `$2008`. For the 6502 comparison,
   immediate LDA uses `A9` and zero-page LDA uses `A5`.
2. No. Span limits and supported fixup width/kind, offsets and section context
   still matter. The method can reject malformed or unsupported effects.
3. No. Target semantics belong to family/package definitions and their
   specialized implementation boundaries. Shared result consumption stays generic.

</details>

**Deliverable:** two LDA opcodes and a section sketch marking the patch site and target.
Your next lesson follows the assembled state into files.

## Optional chapter — Three outcomes and two kinds of deferred work

Allow about 10 extra minutes; this is outside the core lesson.

The package instruction route returns a nested outcome for a reason. A successful
match, no result from that route, and a failure are distinct states. Treating every
error as “try another encoder” could hide a real invalid operand behind an
unrelated fallback. Treating every absence as a hard error would prevent an
allowed alternative implementation from participating.

Return to `try_encode_instruction_via_package_before_family_callbacks` in
[instruction processing](../../../crates/opforge-asm/src/asmline_instruction.rs).
Read the complete match arms, especially `Ok(None)` and `Err(err)`, not just
`Ok(Some(...))`. A route can be unavailable before this match too, for example
when its family policy is not enabled. The surrounding caller decides how an
absent result participates in the rest of dispatch.

Now inspect `PortableFixupInput`, `PortableFixupContext` and `PortableFixupResult`
in [the fixup VM](../../../crates/opforge-vm/src/fixup_vm.rs). A symbolic value
may need assembly-time resolution; a resolved address-bearing value may still
need a relocation in the output. These are different obligations. The result
therefore records bytes, output fixups, deferred inputs and position evidence.
The assembler consumes that evidence to decide whether the chosen output can
represent the instruction safely. A present numeric value alone does not certify
that a relocatable executable is correct.

**Explore:** if an operand has resolved numerically, can the output writer always
discard its target/relocation information?

<details><summary>Reasoning hint</summary>

No. Later placement or loading can move addresses. Whether relocation is needed
depends on the value's meaning, the field's transformation and the output format,
not solely on whether lookup currently returns a number.

</details>
