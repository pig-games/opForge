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

Keep these interfaces in view; leave opcode dispatch loops for a later session.

## Trace two instructions

Use `entry lda #COUNT` and `sta $0400`, with `COUNT = 1 + 2` and target 6502.
Place five labels on paper: bound operands, candidate selection, encoding result,
layout, artifact. Draw the package context entering candidate selection.

`encode` receives bounded numeric operand tokens and mnemonic/qualifier identity;
its contract says no source spelling is consulted. Success returns status zero,
a borrowed Result, byte count and payload. The next encoding attempt invalidates
that borrow, so the layout owner must consume or copy what it needs in time.

The VM Result carries fixup count and position evidence. The concrete immediate
and absolute operands here need not produce unresolved relocations; explain why
“can return fixups” does not mean every instruction must have one. For a future
cross-module address, keep the target identity separate from its eventual address.

Layout performs sizing and final emission as section geometry converges. Output
writing consumes the completed assembly; it does not decide the grammar of `lda`.
`artifacts.write` writes CLI/source-directed outputs and owns reusable scratch
until `finish`; its borrowed assembly views remain owned elsewhere.

Native TKVM tokenizes; PRVM processes parser/statement requests; EXVM lowers bound
expression tokens; ExprVM evaluates expression programs. Encoding and Value VMs
have their own contracts. The implementation's `.macro` expansion during build is
not the same event as executing a package program on this user's source.

## Check your reasoning

- Can a caller save the returned payload pointer across another `encode` call?
- Must the two concrete instructions produce an unresolved fixup?
- Does `artifacts.write` select a CPU operand grammar?

<details><summary>Check your reasoning</summary>

No: the next attempt invalidates that borrow. No: fixed concrete operands can be
encoded without unresolved targets; fixup/position evidence is conditional.
No: target-specific recognition/encoding comes through packages and specialized
boundaries; artifact writing consumes the completed result.

</details>

Deliverable: a five-stage sketch with a lifetime bracket around the encoding
Result and a separate arrow for any deferred address/fixup information.

Optional: the [native VM table](../native.md) points to each executor. Compare
responsibilities with the Rust lessons, rather than matching function names.

[Previous: Modules](15-native-modules.md) · [Course index](README.md) ·
[Next: Native memory](17-native-memory.md)
