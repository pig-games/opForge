# 13. Enter the native product

You will follow one Shell invocation into the assembly driver and distinguish
implementation imports from the user's assembly directives.

Spend 18 minutes: recap 3, bounded reading 6, trace 6, check 3.
The preceding Rust lessons supply concepts. Native register ABIs supply new rules.

## Read three stops

1. [main.asm](../../../native/motorola68000/amigaos/main.asm), `start` and its
   surrounding engine-selection directives. Skip the Hunk-services branches.
2. [cli/entry.asm](../../../native/motorola68000/amigaos/cli/entry.asm), `start`
   read the ABI comment, locate the three calls through `target.select`, then read
   `callAssembler` through the indirect `jsr (a2)` (about 25 lines).
3. [assembler/driver.asm](../../../native/motorola68000/amigaos/assembler/driver.asm),
   `assemble` ABI through `done` (about 60 lines). Also keep
   [api.asm](../../../native/motorola68000/amigaos/assembler/api.asm), `Result` and
   `Request`, beside the call as a field reference.

Stop at those boundaries. Do not read the entire driver yet.

## Trace a request

Use the familiar source as your paper input:

```asm
.cpu 6502
COUNT = 1 + 2
entry lda #COUNT
      sta $0400
```

Imagine the Shell has selected its path. Draw
`main.start → cli.start → driver.assemble` for direct assembly of `main.asm`
with no engine selector. The package builder defaults to the shared-library
route, so also sketch the vector call for an installed release. Label
A0 as catalog, argument string at `args.parse`, then `api.Request` at the engine.
On the source-linked route A1 supplies the entry to the CLI. On both routes
A1 points to `api.Result` when calling the engine.
Each call has its own register contract.

Find where `args.parse`, `input.resolve` and `target.select` run. Find
`api.Request.Catalog` and `SourcePath` assignments, then `lea Result,a1`.
The CLI closes its DOS handle before the engine call. The driver acquires its own
resources. Follow the source-linked indirect target back to `main` and its imported
`assemble` symbol. With the static archive define, that target comes from
`libopforge.lib`. With the shared-library define, the CLI opens `opforge.library`
and calls its ASSEMBLE vector. The Request/Result boundary stays the same.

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

No. Every call's ABI defines A0, and the engine receives an API Request there.
Shell policy begins in `cli/entry.asm` and its argument/input/target collaborators.
The implementation remains 68020. The selected target package supplies 6502 rules.

</details>

Deliverable: a small call sketch with the value of A0 on each relevant
boundary and one sentence explaining implementation CPU versus assembled CPU.

For more context, use the [native reference](../native.md), “Composition boundary.”

## Optional chapter — Register preservation is not ownership

Allow about 10 extra minutes, outside the 18-minute core lesson.

The ABI for [`cli.start`](../../../native/motorola68000/amigaos/cli/entry.asm)
promises to preserve D2–D7/A2–A6. Its opening `movem.l` saves those registers
and its exit restores them. This protects the caller's machine state even though
the body uses A6 as a library base. It does not promise that every pointer passed
to another routine stays live, or that the memory behind a preserved register
remains unchanged. Register preservation and allocation ownership answer different
questions.

Notice the second mechanism: `CatalogPointer` retains the incoming catalog
address while A0 is reused for argument parsing and request construction. The
composition root keeps the catalog alive. Storing the address merely makes it
available again. The linked route also saves `AssembleEntry`. Similarly, `Config`
contains addresses into argument storage.
Those fields do not copy every source-path string into independently owned memory.
The synchronous engine call therefore matters: request storage and its
referents must remain usable while the driver consumes them.

Closing the CLI's DOS handle before calling the driver demonstrates another
boundary. A library base is a resource acquired for a particular owner, rather
than a global entitlement inherited by every downstream routine. The driver
establishes its own resource lifetime. This costs explicit setup and cleanup but
makes its assembly entry usable without depending on an undocumented CLI handle.
At `driver.assemble`, find `ActiveRequest`: a second active call returns
`api.BUSY`. Preserving registers supplies no concurrent engine state. Trace
validation of a misaligned Request and the Result status written on rejection.
When tracing an unfamiliar call, annotate its register contract, referenced-memory
owner and admission status separately.

Further exploration: would preserving A0 on return make a borrowed path owned?

<details><summary>Hinted answer</summary>

No. Restoring the address does not copy the string or extend its owner's lifetime.
Look separately for allocation, release and the duration of the synchronous call.

</details>

[Previous: Rust outputs](12-rust-outputs.md) · [Course index](README.md) ·
[Next: Native preparation](14-native-preparation.md)
