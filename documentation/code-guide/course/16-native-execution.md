# 16. Connect encoding, fixups and output

You will follow the native encoding boundary through a borrowed result into
layout and artifact writing, using the Rust VM concepts without assuming equal APIs.

Spend 18 minutes: recap 3, bounded reading 6, trace 6, check 3.
Recall that grammar programs, expression evaluation and byte encoding have distinct jobs.

## Read three stops

1. [vm/encoding/runtime.asm](../../../native/motorola68000/amigaos/vm/encoding/runtime.asm),
   `RelativeField`, `Result` and `Context` (about 75 lines).
2. [layout/encoding.asm](../../../native/motorola68000/amigaos/assembler/layout/encoding.asm),
   `encode` ABI comment and initialization through `splitOperands` (about 35 lines).
3. [output/artifacts.asm](../../../native/motorola68000/amigaos/assembler/output/artifacts.asm),
   `write` and `finish`, including their ABI comments (about 30 lines).

Keep these interfaces in view. Leave opcode dispatch loops for a later session.

## Trace two instructions

Use `entry lda #COUNT` and `sta $0400`, with `COUNT = 1 + 2` and target 6502.
Place five labels on paper: bound operands, candidate selection, encoding result,
layout, artifact. Draw the package context entering candidate selection. For the concrete
6502 case, write the expected flat payload `A9 03 8D 00 04`: two bytes for
`lda #3` and three for `sta $0400`. This is a paper prediction to compare with
package rules, rather than a claim that this lesson executed the native product.

`encode` receives bounded numeric operand tokens and mnemonic/qualifier identity. Its contract says no source spelling is consulted. Success returns status zero,
a borrowed Result, byte count and payload. The next encoding attempt invalidates
that borrow, so the layout owner must consume or copy what it needs in time.

The VM Result carries fixup count and position evidence. The concrete immediate
and absolute operands here need not produce unresolved relocations. Explain why
“can return fixups” does not mean every instruction must have one. For a future
cross-module address, keep the target identity separate from its eventual address.

Layout performs sizing and final emission as section geometry converges. Output
writing consumes the completed assembly. It does not decide the grammar of `lda`.
`artifacts.write` writes CLI/source-directed outputs and owns reusable scratch
until `finish`. Its borrowed assembly views remain owned elsewhere.

Native TKVM tokenizes. PRVM processes parser/statement requests. EXVM lowers bound
expression tokens. ExprVM evaluates expression programs. Encoding and Value VMs
have their own contracts. The implementation's `.macro` expansion during build is
not the same event as executing a package program on this user's source.

## Check your reasoning

- Can a caller save the returned payload pointer across another `encode` call?
- Must the two concrete instructions produce an unresolved fixup?
- Does `artifacts.write` select a CPU operand grammar?

<details><summary>Check your reasoning</summary>

No: the next attempt invalidates that borrow. No: fixed concrete operands can be
encoded without unresolved targets. Fixup/position evidence is conditional.
No: target-specific recognition/encoding comes through packages and specialized
boundaries. Artifact writing consumes the completed result.

</details>

Deliverable: a five-stage sketch with a lifetime bracket around the encoding
Result and a separate arrow for any deferred address/fixup information.

Optional: the [native VM table](../native.md) points to each executor. Compare
responsibilities with the Rust lessons, rather than matching function names.

## Optional chapter — A fixup preserves a question for a later owner

Allow about 10 extra minutes, outside the 18-minute core lesson.

Inspect [`layout.encoding.Result`](../../../native/motorola68000/amigaos/assembler/layout/encoding.asm).
Alongside payload bytes it reserves parallel arrays for fixup offsets, addends,
widths, targets and identities. Those fields illustrate why a deferred address is
more than a missing integer. A later owner needs to know where the field belongs,
what kind of target it refers to and how to combine the eventual address with an
addend. Writing zero into the payload without retaining that evidence would lose
the information needed to finish the instruction correctly.

The result begins with the encoding VM's result structure. Compile-time assertions
check this prefix and the offsets of subsequent fields. That layout permits a
shared prefix to be addressed consistently while the assembler retains additional
metadata. The assertions catch accidental structure drift during assembly. They
do not prove that every produced fixup has the right semantic target. Layout
checks and behavioral checks cover different failure modes.

This also clarifies the borrowed-result constraint from the core lesson. Saving
only payload bytes may be insufficient when an instruction carries deferred
references. A consumer that needs the result after another encoding attempt must
retain the relevant fixup evidence as well as the bytes. Copying everything can
cost memory and bandwidth. Consuming the result immediately keeps ownership small
but requires deliberate ordering. Concrete immediate operands avoid some deferred
work, while cross-module references require identity to survive until address
placement has enough information to resolve them.

Further exploration: would copying the payload alone preserve a cross-module
instruction for final layout?

<details><summary>Hinted answer</summary>

Only if no deferred information is needed. Follow fixup count and metadata before
assuming the byte buffer is a complete instruction result.

</details>

[Previous: Modules](15-native-modules.md) · [Course index](README.md) ·
[Next: Native memory](17-native-memory.md)
