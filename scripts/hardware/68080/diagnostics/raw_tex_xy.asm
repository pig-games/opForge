.module main
; Run the TEX reads before considering any REX writes.
        .cpu 68080
        .region ram, $0000, $ffff
        .section code, kind=code
SysBase = 4
OpenLibrary = -552
CloseLibrary = -414
PutStr = -948
Op = $3e
Message .macro
        .byte "OBS raw_tex_xy",10,0
.endmacro
Texture .macro offset,fill
        .for i in 0..=255
        .byte (.offset+i)&$ff
        .endfor
.endmacro
        .include "texture_xy.i"
        .endsection
        .place code in ram
        .output "build/raw_tex_xy.hunk", format=hunk, sections=code
.endmodule
