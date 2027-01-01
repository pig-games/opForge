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
        FSTORE.D FP20,(A0)
        LEA value,A0
        FLOAD.D (A0),FP20
        LEA records,A3
        ; NEWFPU 7, FSTORE.L FP20 with the same four EA selectors.
        BSR setup
        .word $fc81,$4002
        BSR snapshot
        BSR setup
        .word $fc89,$4002
        BSR snapshot
        BSR setup
        .word $fd81,$4002
        BSR snapshot
        BSR setup
        .word $fd89,$4002
        BSR snapshot
        LEA saved,A0
        DATALDM (A0)+,D9,#0
        DATALDM (A0)+,D17,#0
        DATALDM (A0)+,D25,#0
        ADDRLDM (A0)+,A9,#0
        FLOAD.D (A0),FP20
        BRA capture
setup:
        MOVEQ #11,D1
        LEA seeds,A0
        DATALDM (A0)+,D9,#0
        DATALDM (A0)+,D17,#0
        DATALDM (A0),D25,#0
        ; Both address candidates point inside guarded fixture storage.
        LEA low,A1
        LEA high,A0
        LEA 0(A0),A9
        BSR snapshot
        RTS
snapshot:
        MOVE.L D1,(A3)+
        DATASTM D9,#0,(A3)+
        DATASTM D17,#0,(A3)+
        DATASTM D25,#0,(A3)+
        MOVE.L A1,(A3)+
        ADDRSTM A9,#0,(A3)+
        ; Never dereference a potential result register.
        LEA low,A0
        MOVE.L (A0),(A3)+
        LEA high,A0
        MOVE.L (A0),(A3)+
        RTS
capture:
        .include "capture.i"
observed_msg:
        .byte "OBS raw_fp_writes",10,0
        .align 4
saved:
        .for 6
        .long 0
        .endfor
value:
        .long $405ec000,0
seeds:
        .long 22,33,44
results:
        .long $a5a5a5a5
records:
        .for 64
        .long 0
        .endfor
        .long $5a5a5a5a
        .long $a5a5a5a5
low:
        .long 101,102,103,104
        .long $5a5a5a5a
        .long $a5a5a5a5
high:
        .long 201,202,203,204
        .long $5a5a5a5a
results_end:
        .endsection
        .place code in ram
        .output "build/raw_fp_writes.hunk", format=hunk, sections=code
.endmodule
