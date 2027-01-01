.module main
; Read-only field controls. Inspect before running raw_rex_axes.
        .cpu 68080
        .fpu 68080
        .region ram, $0000, $ffff
        .section code, kind=code
SysBase = 4
OpenLibrary = -552
CloseLibrary = -414
PutStr = -948
Op = $3e
Message .macro
        .byte "OBS raw_tex_axes",10,0
.endmacro
Texture .macro offset,fill
        .for i in 0..=127
        .byte .offset+i
        .endfor
.endmacro
        .include "texture_fields.i"
        .include "texture_axes.i"
        .endsection
        .place code in ram
        .output "build/raw_tex_axes.hunk", format=hunk, sections=code
.endmodule
