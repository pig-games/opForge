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
        DATASTM D9,#0,(A0)+
        DATASTM D17,#0,(A0)+
        DATASTM D25,#0,(A0)+
        ADDRSTM A9,#0,(A0)+
        FSTORE.D FP8,(A0)+
        FSTORE.D FP20,(A0)+
        FSTORE.D FP24,(A0)
        LEA two,A0
        FLOAD.D (A0)+,FP8
        DATALDM (A0)+,D9,#0
        DATALDM (A0)+,D17,#0
        DATALDM (A0),D25,#0
        LEA buffers,A1
        LEA 32(A1),A9
        MOVEQ #11,D1
        LEA samples,A0
        BSR sample
        ; Change A1 alone, then D1 alone, then the four upper decoys.
        LEA 16(A1),A1
        BSR sample
        MOVEQ #-13,D1
        BSR sample
        LEA other,A2
        DATALDM (A2)+,D9,#0
        DATALDM (A2)+,D17,#0
        DATALDM (A2),D25,#0
        LEA 32(A1),A9
        BSR sample
        LEA saved,A0
        DATALDM (A0)+,D9,#0
        DATALDM (A0)+,D17,#0
        DATALDM (A0)+,D25,#0
        ADDRLDM (A0)+,A9,#0
        FLOAD.D (A0)+,FP8
        FLOAD.D (A0)+,FP20
        FLOAD.D (A0),FP24
        BRA capture
sample:
        ; Snapshot candidate registers and the two pointed-to longs.
        MOVE.L D1,(A0)+
        DATASTM D9,#0,(A0)+
        DATASTM D17,#0,(A0)+
        DATASTM D25,#0,(A0)+
        MOVE.L A1,(A0)+
        ADDRSTM A9,#0,(A0)+
        MOVE.L (A1),(A0)+
        LEA (A9),A2
        MOVE.L (A2),(A0)+
        ; NEWFPU 6, FLOAD.L to FP20. Toggle EA bit 3 and W1 bit 8.
        .word $fc81,$4001
        FSTORE.D FP20,(A0)+
        .word $fc89,$4001
        FSTORE.D FP20,(A0)+
        .word $fd81,$4001
        FSTORE.D FP20,(A0)+
        .word $fd89,$4001
        FSTORE.D FP20,(A0)+
        ; NEWFPU 13, FMUL.L with FP8 = 2.0 to FP24, same selectors.
        .word $fc41,$880b
        FSTORE.D FP24,(A0)+
        .word $fc49,$880b
        FSTORE.D FP24,(A0)+
        .word $fd41,$880b
        FSTORE.D FP24,(A0)+
        .word $fd49,$880b
        FSTORE.D FP24,(A0)+
        RTS
capture:
        .include "capture.i"
observed_msg:
        .byte "OBS raw_fp_reads",10,0
        .align 4
saved:
        .for 10
        .long 0
        .endfor
two:
        .long $40000000,0
        .long 22,33,44
other:
        .long 55,66,77
buffers:
        .long 101,0,0,0
        .long 102,0,0,0
        .long 103,0,0,0
        .long 104,0,0,0
results:
        .long $a5a5a5a5
samples:
        .for 96
        .long 0
        .endfor
        .long $5a5a5a5a
results_end:
        .endsection
        .place code in ram
        .output "build/raw_fp_reads.hunk", format=hunk, sections=code
.endmodule
