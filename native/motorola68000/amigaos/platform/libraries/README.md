# AmigaOS source modules

Add this directory as a module root with `-M`. Each module can be imported
independently by a 680x0 project and inherits its existing CPU selection.
The modules have no opForge runtime dependencies.

| Module | Interface |
| --- | --- |
| `amigaos.exec` | ExecBase, the vectors used by Native opForge, and inline `openLibrary` and `closeLibrary` segments |
| `amigaos.dos` | DOS vectors, file modes, process output fields, `Fib` and `DateStamp` |
| `amigaos.timer` | `ReadEClock`, the EClock unit and request size, and `EClockVal` |

```sh
opforge app.asm -M native/motorola68000/amigaos/platform/libraries
```

The `amigaos.exec` segments load ExecBase into `A6`. Pass the library name
in `A1` and its minimum version in `D0` to `.exec.openLibrary`. Check the
returned base in `D0` before saving it. Each successful open has a matching
close. The same caller can keep several libraries open and choose which one
to call by loading its saved base into `A6`.

```asm
    .use amigaos.exec as exec
    .use amigaos.dos as dos

    ; DosBase and ArithBase contain bases from earlier successful opens.
    movea.l DosBase, a6
    jsr dos.OUTPUT(a6)

    movea.l ArithBase, a6
    jsr -30(a6)  ; first arith.library export

    ; Close arith.library when done with it. DosBase is still available.
    movea.l ArithBase, a1
    .exec.closeLibrary
```

The vector constants assemble into direct calls. Each caller owns its
library bases, file handles and error handling. When passing a `dos.Fib` to
`Examine` or `ExNext`, align the buffer to `dos.FIB_ALIGNMENT`.
