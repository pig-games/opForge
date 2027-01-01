.module main
; Run only after matching the read controls and checking all write bounds.
        .cpu 68080
        .fpu 68080
        .region ram, $0000, $ffff
        .section code, kind=code
SysBase = 4
OpenLibrary = -552
CloseLibrary = -414
PutStr = -948
Op = $3f
Message .macro
        .byte "OBS raw_rex_axes",10,0
.endmacro
Texture .macro offset,fill
        .for 32
        .long .fill
        .endfor
.endmacro
        .include "texture_fields.i"
        .include "texture_axes.i"
        .endsection
        .place code in ram
        .output "build/raw_rex_axes.hunk", format=hunk, sections=code
.endmodule
