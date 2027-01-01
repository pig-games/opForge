.module main
; VMOVE16C, .BM and .WM with (A0),(A1). Report the bytes and both cursor deltas.
        .cpu 68080
        .region ram, $0000, $ffff
        .section code, kind=code
SysBase = 4
OpenLibrary = -552
CloseLibrary = -414
PutStr = -948
Update = 0
Message .macro
        .byte "OBS raw_vstat",10,0
.endmacro
        .include "vmove_sign.i"
        .endsection
        .place code in ram
        .output "build/raw_vstat.hunk", format=hunk, sections=code
.endmodule
