# 13. Enter the native product

You will follow one Shell invocation into the assembly driver and distinguish
implementation imports from the user's assembly directives.

Spend 18 minutes: recap 3, bounded reading 6, trace 6, check 3.
The preceding Rust lessons supply concepts; native register ABIs supply new rules.

## Read three stops

1. [main.asm](../../../native/motorola68000/amigaos/main.asm), `start` and its
   surrounding module (the whole file, about 20 lines).
2. [cli/entry.asm](../../../native/motorola68000/amigaos/cli/entry.asm), `start`
   from its ABI comment through `target.select` (about 45 lines), then only the
   `execute` label through `jsr app.execute` (about 15 lines).
3. [assembler/driver.asm](../../../native/motorola68000/amigaos/assembler/driver.asm),
   `Frame` and `execute` through the first request-setting copies (about 55 lines).

Stop at those boundaries. Do not read the entire driver yet.

## Trace a request

Use the familiar source as your paper input:

```asm
.cpu 6502
COUNT = 1 + 2
entry lda #COUNT
      sta $0400
```

Imagine the Shell has selected its path. Draw `main.start → cli.start →
app.execute`. Label A0 at each boundary: catalog at native entry, argument string
for parsing, and driver Frame at assembly entry. These are different values at
different calls, not one pointer passed unchanged through the program.

Find where `args.parse`, `input.resolve` and `target.select` run. Then find where
the request passes a catalog and source path to the driver. The CLI closes its
own DOS handle before `app.execute`; the driver manages its own resources.

In `main.asm`, `.cpu 68020` selects the implementation processor. The user's
`.cpu 6502` selects an assembled target through package-backed processing.
The resulting 6502 bytes do not make the Amiga executable a 6502 program.

`.use opforge.cli.entry as cli` imports another implementation module. The
catalog `.include` inserts source into the current module. The driver similarly
imports owners with `.use` and includes private implementation fragments.
Those source-organization choices are separate from native routines that process
a user's `.use` dependency or expand a user's `.include`.

## Check your reasoning

- Does A0 always denote the catalog after `main.start`?
- Where should you first look for Shell argument policy?
- Does changing the user's CPU require changing `main.asm` to `.cpu 6502`?

<details><summary>Check your reasoning</summary>

No: every call's ABI defines A0, and the driver receives a Frame there.
Shell policy begins in `cli/entry.asm` and its argument/input/target collaborators.
The implementation remains 68020; the selected target package supplies 6502 rules.

</details>

Deliverable: a small call sketch with the value of A0 on each relevant
boundary and one sentence explaining implementation CPU versus assembled CPU.

For more context, use the [native reference](../native.md), “Composition boundary.”

[Previous: Rust outputs](12-rust-outputs.md) · [Course index](README.md) ·
[Next: Native preparation](14-native-preparation.md)
