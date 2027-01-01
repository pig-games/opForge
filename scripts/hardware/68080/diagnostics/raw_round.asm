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
        FSTORE.D FP4,(A0)+
        FSTORE.D FP20,(A0)+
        LEA observed,A1
        FMOVE.L FPCR,D0
        MOVE.L D0,(A1)+
        LEA values,A0
        FLOAD.D (A0)+,FP17
        ; Raw NEWFPU 6, 20, 21 and 7. Use FP1 with an FP17 decoy.
        .for 44
        .word $fc10,$1041 ; FLOAD.D (A0),FP1
        .word $fc41,$54ed ; FINT FP1,FP20
        .word $fc01,$64ed ; FINTRZ FP1,FP4
        FSTORE.D FP20,(A1)+
        FSTORE.D FP4,(A1)+
        .word $fc10,$544d ; FINT.D (A0),FP4
        .word $fc50,$644d ; FINTRZ.D (A0),FP20
        FSTORE.D FP4,(A1)+
        FSTORE.D FP20,(A1)+
        FSTORE.D FP1,(A1)+
        FSTORE.D FP17,(A1)+
        .word $fc02,$1022 ; FSTORE.S FP1,D2
        MOVE.L D2,(A1)+
        .word $fc11,$1022 ; FSTORE.S FP1,(A1)
        LEA 8(A1),A1
        LEA 8(A0),A0
        .endfor
        FMOVE.L FPCR,D0
        MOVE.L D0,(A1)+
        LEA saved,A0
        FLOAD.D (A0)+,FP1
        FLOAD.D (A0)+,FP17
        FLOAD.D (A0)+,FP4
        FLOAD.D (A0)+,FP20
        .include "capture.i"
observed_msg:
        .byte "OBS raw_round",10,0
        .align 4
saved:
        .for 8
        .long 0
        .endfor
values:
        .long $c0268000,$00000000
        ; Positive magnitudes. One binary64 step below, at and above each half.
        .long $3fdfffff,$ffffffff
        .long $3fe00000,$00000000
        .long $3fe00000,$00000001
        .long $3ff7ffff,$ffffffff
        .long $3ff80000,$00000000
        .long $3ff80000,$00000001
        .long $4003ffff,$ffffffff
        .long $40040000,$00000000
        .long $40040000,$00000001
        .long $400bffff,$ffffffff
        .long $400c0000,$00000000
        .long $400c0000,$00000001
        ; Fractions of a single-precision step near 1, then just below 2.
        .long $3ff00000,$08000000
        .long $3ff00000,$10000000
        .long $3ff00000,$18000000
        .long $3ff00000,$20000000
        .long $3ff00000,$28000000
        .long $3ff00000,$30000000
        .long $3ff00000,$38000000
        .long $3ff00000,$3fffffff
        .long $3ff00000,$40000000
        .long $3fffffff,$ffffffff
        ; Negative magnitudes. One binary64 step below, at and above each half.
        .long $bfdfffff,$ffffffff
        .long $bfe00000,$00000000
        .long $bfe00000,$00000001
        .long $bff7ffff,$ffffffff
        .long $bff80000,$00000000
        .long $bff80000,$00000001
        .long $c003ffff,$ffffffff
        .long $c0040000,$00000000
        .long $c0040000,$00000001
        .long $c00bffff,$ffffffff
        .long $c00c0000,$00000000
        .long $c00c0000,$00000001
        ; Fractions of a single-precision step near 1, then just below 2.
        .long $bff00000,$08000000
        .long $bff00000,$10000000
        .long $bff00000,$18000000
        .long $bff00000,$20000000
        .long $bff00000,$28000000
        .long $bff00000,$30000000
        .long $bff00000,$38000000
        .long $bff00000,$3fffffff
        .long $bff00000,$40000000
        .long $bfffffff,$ffffffff
results:
        .long $a5a5a5a5
observed:
        .for 662
        .long $cccccccc
        .endfor
        .long $5a5a5a5a
results_end:
        .endsection
        .place code in ram
        .output "build/raw_round.hunk", format=hunk, sections=code
.endmodule
