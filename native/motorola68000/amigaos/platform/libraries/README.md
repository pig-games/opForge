# AmigaOS source modules

Add this directory as a module root with `-M`. Each module can be imported
independently by a 680x0 project and inherits its existing CPU selection.
The modules have no opForge runtime dependencies.

| Module | Interface |
| --- | --- |
| `amigaos.exec` | ExecBase, vectors, memory flags, and inline `openLibrary`, `closeLibrary`, `allocMem`, and `freeMem` segments |
| `amigaos.dos` | DOS vectors, file modes, process output fields, `Fib`, `DateStamp` and a public `base` slot |
| `amigaos.dos.interface` | DOS declarations for callers that already own their library base pointer |
| `amigaos.timer` | `ReadEClock`, the EClock unit and request size, and `EClockVal` |
| `amigaos.calls` | The `.call` macro for modules that export a base and vector offsets |

```sh
opforge app.asm -M native/motorola68000/amigaos/platform/libraries
```

The `amigaos.exec` segments load ExecBase into `A6`. `.exec.openLibrary`
accepts positional and named arguments.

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

`.exec.allocMem` takes the size in `D0` and a combination of `exec.MEMF_*`
flags in `D1`. It returns the address or zero in `D0`. To release the block
with `.exec.freeMem`, pass its address in `A1` and its size in `D0`.

Import `call` and pass the library's import alias and the vector name. The
macro emits a `movea.l` from the module's public `base` into `A6`, followed
by a `jsr` through that vector. Set the arguments and read the results
according to the library's calling convention.
Each call reloads `A6`, so calls to different open libraries can interleave.

```asm
    .use amigaos.exec as exec
    .use amigaos.dos as dos
    .use amigaos.calls (call)

    ; After a successful OpenLibrary for dos.library, save its returned base.
    move.l d0, dos.base
    .call dos, OUTPUT

    moveq #0, d1
    .call exec, AVAIL_MEM

    movea.l dos.base, a1
    .exec.closeLibrary
    clr.l dos.base
```

`exec.base` names address 4, where the system stores ExecBase. For DOS and timer, the caller
stores the open base in `dos.base` or `timer.base`. Select the
`library_bases` BSS section in a Hunk output that uses those slots, or map it
into another selected BSS section. A project library can use `.call` too by
exporting a `base` slot and its vector constants.

When passing a `dos.Fib` to
`Examine` or `ExNext`, align the buffer to `dos.FIB_ALIGNMENT`.
