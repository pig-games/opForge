# AmigaOS source modules

Add this directory as a module root with `-M`. Each module can be imported
independently by a 680x0 project and inherits its existing CPU selection.
The modules have no opForge runtime dependencies.

| Module | Interface |
| --- | --- |
| `amigaos.exec` | ExecBase, vectors, memory flags, and function helpers such as `openLibrary`, `availMem`, and `openDevice` |
| `amigaos.dos` | DOS vectors, file modes, process output fields, `Fib`, `DateStamp`, a public `base` slot, and function helpers such as `open`, `write`, and `close` |
| `amigaos.dos.interface` | DOS declarations and function helpers for callers that already own their library base pointer |
| `amigaos.timer` | The `readEClock` helper, the EClock unit and request size, `EClockVal`, and a public `base` slot |
| `amigaos.calls` | The `.call` macro for modules that export a base and vector offsets |

```sh
opforge app.asm -M native/motorola68000/amigaos/platform/libraries
```

## Calling functions

Each helper expands inline to argument setup and a library-vector `jsr`.
Pass assembler operands positionally or use `name=value` to supply just the
ones you need. Omitted arguments use the registers already set by the caller.
The helper loads explicit operands in signature order, then loads the library
base into `A6`. If a source operand depends on a register the helper would
overwrite earlier, set up the registers yourself and omit those arguments.

Exec helpers load the system base from address 4 by default. DOS and timer
helpers load their module's `base` slot by default. Pass `base=a6` to keep
using the base already in `A6`, or pass another operand such as `base=a5`.
The `amigaos.dos.interface` helpers call through the DOS base already in
`A6` and take their arguments from the ABI registers by default. Use the
same operand names as the owned DOS helpers, such as
`.dos.rename oldName=sp, newName=a4` or
`.dos.write file=d4, buffer=a0, length=d6`. This import has no library base
storage.

```asm
    .use amigaos.exec as exec
    .use amigaos.dos as dos
    .use amigaos.timer as clock

    ; With a successful DOS OpenLibrary result in D0.
    move.l d0, dos.base
    .dos.output
    .dos.write file=d0, buffer=#message, length=#messageLength, base=a6

    .exec.availMem flags=#0

    ; The caller has opened timer.device and saved its base in clock.base.
    lea sample, a0
    .clock.readEClock

    .exec.closeLibrary library=dos.base
    clr.l dos.base
```

`exec.base` names address 4, where the system stores ExecBase. Select the
`library_bases` BSS section in a Hunk output that uses `dos.base` or
`clock.base`, or map it into another selected BSS section.
Align a `dos.Fib` passed to `.dos.examine` or `.dos.exNext` to `dos.FIB_ALIGNMENT`.
See [exec.asm](exec.asm), [dos_calls.i](dos_calls.i), and [timer.asm](timer.asm)
for all signatures, ABI registers, and results.

## Opening a library

`.exec.openLibrary` accepts a library name string and numeric version and
revision arguments.

```asm
    .exec.openLibrary "dos", 37
    .exec.openLibrary lib="LIBS:dos.library", version=37, revision=2
```

A bare name gets the `.library` suffix. Names containing a dot, colon, or
slash are used as written. Omit `lib` to use the NUL-terminated name already
in `A1`, and omit `version` to use the minimum version already in `D0`.
If supplied, `revision` is checked when the library version matches the
requested version. A newer version satisfies the request. Check `D0` for a
nonzero base before saving it. Each successful open has a matching close.

## Calling a vector directly

Import `call` from `amigaos.calls` for generic calls such as `.call dos, OUTPUT`.
The macro loads the imported module's `base` into `A6` and jumps through the
given vector. The caller sets up the function's arguments. A project library
can use the same macro by exporting a `base` slot and its vector constants.
