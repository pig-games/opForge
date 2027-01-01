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
        FSTORE.D FP1,(A0)+
        FSTORE.D FP17,(A0)+
        FSTORE.D FP8,(A0)+
        FSTORE.D FP24,(A0)+
        LEA observed,A1
        FMOVE.L FPCR,D0
        MOVE.L D0,(A1)+
        LEA values,A0
        FLOAD.D (A0)+,FP1
        ; Swap the destinations between the register and memory trials.
        ; Report both results before each swap. Never write FPCR.
        .for 24
        FLOAD.D (A0),FP17
        FINT FP17,FP8
        FINTRZ FP17,FP24
        FSTORE.D FP8,(A1)+
        FSTORE.D FP24,(A1)+
        FINT.D (A0),FP24
        FINTRZ.D (A0),FP8
        FSTORE.D FP24,(A1)+
        FSTORE.D FP8,(A1)+
        FSTORE.D FP17,(A1)+
        FSTORE.D FP1,(A1)+
        FSTORE.S FP17,D1
        MOVE.L D1,(A1)+
        FSTORE.S FP17,(A1)
        LEA 8(A1),A1
        LEA 8(A0),A0
        .endfor
        FMOVE.L FPCR,D0
        MOVE.L D0,(A1)+
        LEA saved,A0
        FLOAD.D (A0)+,FP1
        FLOAD.D (A0)+,FP17
        FLOAD.D (A0)+,FP8
        FLOAD.D (A0)+,FP24
        .include "capture.i"
observed_msg:
        .byte "OBS fp_nearest",10,0
        .align 4
saved:
        .for 8
        .long 0
        .endfor
values:
        .long $c0268000,$00000000 ; -11.25
        .long $00000000,$00000000 ; 0.0
        .long $3fd00000,$00000000 ; 0.25
        .long $3fe00000,$00000000 ; 0.5
        .long $3fe80000,$00000000 ; 0.75
        .long $3ff80000,$00000000 ; 1.5
        .long $40020000,$00000000 ; 2.25
        .long $40040000,$00000000 ; 2.5
        .long $40060000,$00000000 ; 2.75
        .long $400c0000,$00000000 ; 3.5
        .long $3ff00000,$10000000 ; 1.0000000596046448
        .long $3ff00000,$30000000 ; 1.0000001788139343
        .long $41700000,$10000000 ; 16777217.0
        .long $80000000,$00000000 ; -0.0
        .long $bfd00000,$00000000 ; -0.25
        .long $bfe00000,$00000000 ; -0.5
        .long $bfe80000,$00000000 ; -0.75
        .long $bff80000,$00000000 ; -1.5
        .long $c0020000,$00000000 ; -2.25
        .long $c0040000,$00000000 ; -2.5
        .long $c0060000,$00000000 ; -2.75
        .long $c00c0000,$00000000 ; -3.5
        .long $bff00000,$10000000 ; -1.0000000596046448
        .long $bff00000,$30000000 ; -1.0000001788139343
        .long $c1700000,$10000000 ; -16777217.0
results:
        .long $a5a5a5a5
observed:
        .for 362
        .long $cccccccc
        .endfor
        .long $5a5a5a5a
results_end:
        .endsection
        .place code in ram
        .output "build/fp_nearest.hunk", format=hunk, sections=code
.endmodule
