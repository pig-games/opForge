.module main
; Hold until all TEX offsets, guards and register snapshots have been checked.
        .cpu 68080
        .region ram, $0000, $ffff
        .section code, kind=code
SysBase = 4
OpenLibrary = -552
CloseLibrary = -414
PutStr = -948
Op = $3f
Message .macro
        .byte "OBS raw_rex_xy",10,0
.endmacro
Texture .macro offset,fill
        .for 64
        .long .fill
        .endfor
.endmacro
        .include "texture_xy.i"
        .endsection
        .place code in ram
        .output "build/raw_rex_xy.hunk", format=hunk, sections=code
.endmodule
