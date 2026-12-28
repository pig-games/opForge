.module main
; Core 13020 diagnostic. Return observations without asserting a CPU pass.
        .cpu 68080
        .fpu 68080
        .region ram, $0000, $ffff
        .section code, kind=code
SysBase = 4
OpenLibrary = -552
CloseLibrary = -414
PutStr = -948
start:
        MOVEM.L D2-D7/A2-A6,-(SP)
        LEA saved,A0
        FSTORE.D FP0,(A0)+
        FSTORE.D FP1,(A0)+
        FSTORE.D FP2,(A0)
        LEA values,A0
        ; NEWFPU 6, 11 and 13. Independent immediate bit patterns.
        ; FLOAD.S #1.5,FP0
        .word $fc3c,$0021,$3fc0,$0000
        FSTORE.D FP0,(A0)+
        ; FADD.D #-0.25,FP0,FP1
        .word $fc3c,$0148,$bfd0,$0000,$0000,$0000
        FSTORE.D FP1,(A0)+
        ; FMUL.S #0.5,FP1,FP2
        .word $fc3c,$122b,$3f00,$0000
        FSTORE.D FP2,(A0)+
        ; FLOAD.S #0.1,FP0 and FLOAD.D #0.1,FP1
        .word $fc3c,$0021,$3dcc,$cccd
        FSTORE.D FP0,(A0)+
        .word $fc3c,$1041,$3fb9,$9999,$9999,$999a
        FSTORE.D FP1,(A0)+
        LEA values,A1
        SUBA.L A1,A0
        LEA delta,A1
        MOVE.L A0,(A1)
        LEA saved,A0
        FLOAD.D (A0)+,FP0
        FLOAD.D (A0)+,FP1
        FLOAD.D (A0),FP2
        .include "capture.i"
observed_msg:
        .byte "OBS raw_fraction",10,0
        .align 4
saved:
        .long 0,0,0,0,0,0
results:
        .long $a5a5a5a5
values:
        .long 0,0,0,0,0,0,0,0,0,0
        .long $5a5a5a5a
delta:
        .long 0
results_end:
        .endsection
        .place code in ram
        .output "build/raw_fraction.hunk", format=hunk, sections=code
.endmodule
