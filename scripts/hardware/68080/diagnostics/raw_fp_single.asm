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
        DATASTM D13,#0,(A0)+
        DATASTM D21,#0,(A0)+
        DATASTM D29,#0,(A0)+
        ADDRSTM A13,#0,(A0)+
        FSTORE.D FP8,(A0)+
        FSTORE.D FP20,(A0)+
        FSTORE.D FP24,(A0)
        LEA two,A0
        FLOAD.D (A0),FP8
        LEA samples,A3
        ; FF=01, register 5. Vary EA bit 3 and W1 bit 8 separately.
        .for selector in {0,8,256,264}
        BSR setup
        .word $fc85+selector,$4021
        FSTORE.D FP20,(A3)+
        .word $fc45+selector,$882b
        FSTORE.D FP24,(A3)+
        ; FSTORE.S FP8 (2.0). Do not use the result as a pointer.
        .word $fc05+selector,$8022
        BSR snapshot
        .endfor
        LEA saved,A0
        DATALDM (A0)+,D13,#0
        DATALDM (A0)+,D21,#0
        DATALDM (A0)+,D29,#0
        ADDRLDM (A0)+,A13,#0
        FLOAD.D (A0)+,FP8
        FLOAD.D (A0)+,FP20
        FLOAD.D (A0),FP24
        BRA capture
setup:
        LEA seeds,A0
        MOVE.L (A0)+,D5
        DATALDM (A0)+,D13,#0
        DATALDM (A0)+,D21,#0
        DATALDM (A0),D29,#0
        LEA low,A5
        LEA high,A0
        LEA 0(A0),A13
snapshot:
        MOVE.L D5,(A3)+
        DATASTM D13,#0,(A3)+
        DATASTM D21,#0,(A3)+
        DATASTM D29,#0,(A3)+
        MOVE.L A5,(A3)+
        ADDRSTM A13,#0,(A3)+
        RTS
capture:
        .include "capture.i"
observed_msg:
        .byte "OBS raw_fp_single",10,0
        .align 4
saved:
        .for 10
        .long 0
        .endfor
two:
        .long $40000000,0
seeds:
        .long $bfc00000,$40200000,$40600000,$40900000
results:
        .long $a5a5a5a5
samples:
        .for 64
        .long 0
        .endfor
        .long $5a5a5a5a
        .long $a5a5a5a5
low:
        .long $41000000,0,0,0
        .long $5a5a5a5a
        .long $a5a5a5a5
high:
        .long $41800000,0,0,0
        .long $5a5a5a5a
results_end:
        .endsection
        .place code in ram
        .output "build/raw_fp_single.hunk", format=hunk, sections=code
.endmodule
