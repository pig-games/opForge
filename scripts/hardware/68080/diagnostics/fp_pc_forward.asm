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
        FSTORE.D FP8,(A0)+
        FSTORE.D FP24,(A0)
        MOVEQ #1,D1
        LEA samples,A0
        ; Each full extension is based at byte 4. The table entries have
        ; a four-byte prefix that D1*4 skips. Operands are 1.5 and 0.25.
        .word $fc3b,$8041,$1d30,$0000,$001e
        .word $fc7b,$8828,$1520,$0020
        FSTORE.D FP8,(A0)+
        FSTORE.D FP24,(A0)+
        BRA.W symbolic
        .long $11223344
        .long $a5a5a5a5,$3ff80000,0
        .long $5a5a5a5a,$3e800000
        .long $55667788
symbolic:
        FLOAD.D doubles.L(PC,D1.L*4),FP8
        FADD.S singles.W(PC,D1.W*4),FP8,FP24
        FSTORE.D FP8,(A0)+
        FSTORE.D FP24,(A0)+
        BRA.W finish
        .long $11223344
doubles:
        .long $a5a5a5a5,$3ff80000,0
singles:
        .long $5a5a5a5a,$3e800000
        .long $55667788
finish:
        LEA saved,A0
        FLOAD.D (A0)+,FP8
        FLOAD.D (A0),FP24
        .include "capture.i"
observed_msg:
        .byte "OBS fp_pc_forward",10,0
        .align 4
saved:
        .long 0,0,0,0
results:
        .long $a5a5a5a5
samples:
        .long 0,0,0,0,0,0,0,0
        .long $5a5a5a5a
results_end:
        .endsection
        .place code in ram
        .output "build/fp_pc_forward.hunk", format=hunk, sections=code
.endmodule
