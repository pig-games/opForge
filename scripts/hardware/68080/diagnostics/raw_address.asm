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
        ADDRSTM A8,#1,(A0)+
        FSTORE.D FP17,(A0)
        LEA results,A3
        ; INT 86. Keep the two EAs fixed and vary only AA and BB.
        BSR setup
        .word $0ed8,$5419
        BSR record
        BSR setup
        .word $0ed8,$5519
        BSR record
        BSR setup
        .word $0ed8,$5459
        BSR record
        BSR setup
        .word $0ed8,$5559
        BSR record
        ; NEWFPU 6/7. Keep FP17 fixed, vary only W1 bit 8.
        BSR setup
        .word $fc98,$1041,$fc99,$1042
        BSR record
        BSR setup
        .word $fd98,$1041,$fc99,$1042
        BSR record
        BSR setup
        .word $fc98,$1041,$fd99,$1042
        BSR record
        BSR setup
        .word $fd98,$1041,$fd99,$1042
        BSR record
        LEA saved,A0
        ADDRLDM (A0)+,A8,#1
        FLOAD.D (A0),FP17
        BRA capture
setup:
        LEA outputs,A1
        MOVEQ #10,D0
fill:
        MOVE.L #$cccccccc,(A1)+
        DBRA D0,fill
        LEA high_input,A0
        LEA 0(A0),A8
        LEA low_input,A0
        LEA high_out,A1
        LEA 0(A1),A9
        LEA low_out,A1
        LEA before,A2
        ADDRSTM A0,#1,(A2)+
        ADDRSTM A8,#1,(A2)
        RTS
record:
        LEA after,A2
        ADDRSTM A0,#1,(A2)+
        ADDRSTM A8,#1,(A2)
        LEA before,A2
        ; Check independent initial pointers and record actual increments.
        MOVE.L 8(A2),D0
        SUB.L (A2),D0
        MOVE.L D0,(A3)+
        MOVE.L 12(A2),D0
        SUB.L 4(A2),D0
        MOVE.L D0,(A3)+
        MOVEQ #3,D1
delta:
        MOVE.L 16(A2),D0
        SUB.L (A2)+,D0
        MOVE.L D0,(A3)+
        DBRA D1,delta
        LEA outputs,A2
        MOVEQ #10,D1
copy:
        MOVE.L (A2)+,(A3)+
        DBRA D1,copy
        RTS
capture:
        .include "capture.i"
observed_msg:
        .byte "OBS raw_address",10,0
        .align 4
saved:
        .long 0,0,0,0
before:
        .long 0,0,0,0
after:
        .long 0,0,0,0
low_input:
        .long $bff00000,0,$11112222,$33334444
high_input:
        .long $400921fb,$54442d18,$aaaa5555,$5a5a1234
outputs:
        .long 0
low_out:
        .long 0,0,0,0,0
high_out:
        .long 0,0,0,0,0
results:
        .for 136
        .long 0
        .endfor
results_end:
        .endsection
        .place code in ram
        .output "build/raw_address.hunk", format=hunk, sections=code
.endmodule
