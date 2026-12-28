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
        LEA results,A3
        ; INT 86, direct and d16 controls.
        BSR setup
        .word $0ed0,$5411
        BSR record
        BSR setup
        .word $0ee8,$5411,$0010
        BSR record
        ; The same brief words on LEA, then VMOVE16 (A2),(A1).
        BSR setup
        .word $45f0,$3400,$0ed2,$5411
        BSR record
        BSR setup
        .word $45f0,$3c00,$0ed2,$5411
        BSR record
        ; If fetched separately, $3400 and $3c00 are MOVE.W D0,D2/D6.
        ; Force separate execution first, then test mode 110.
        BSR setup
        .word $0ed0,$5411,$3400
        BSR record
        BSR setup
        .word $0ed0,$5411,$3c00
        BSR record
        BSR setup
        .word $0ef0,$5411,$3400
        BSR record
        BSR setup
        .word $0ef0,$5411,$3c00
        BSR record
        BRA capture
setup:
        LEA source,A0
        LEA target,A1
        MOVE.L #$a5a5a5a5,-4(A1)
        MOVE.L #$cccccccc,D0
        MOVE.L D0,(A1)
        MOVE.L D0,4(A1)
        MOVE.L D0,8(A1)
        MOVE.L D0,12(A1)
        MOVE.L #$5a5a5a5a,16(A1)
        LEA 32(A0),A2
        MOVE.L A2,D0
        MOVE.L #$22222222,D2
        MOVE.L #$66666666,D6
        MOVEQ #4,D3
        MOVEQ #$15,D1
        MOVE D1,CCR
        RTS
record:
        MOVE CCR,D1
        ANDI.L #$1f,D1
        MOVE.L D1,(A3)+
        ANDI.L #$ffff,D0
        MOVE.L D0,(A3)+
        MOVE.L D2,(A3)+
        MOVE.L D6,(A3)+
        LEA source,A4
        MOVE.L A4,D1
        MOVE.L A2,D0
        SUB.L D1,D0
        MOVE.L D0,(A3)+
        MOVE.L A0,D0
        SUB.L D1,D0
        MOVE.L D0,(A3)+
        LEA target,A4
        MOVE.L A4,D1
        MOVE.L A1,D0
        SUB.L D1,D0
        MOVE.L D0,(A3)+
        MOVE.L D3,(A3)+
        MOVE.L -4(A4),(A3)+
        MOVE.L (A4)+,(A3)+
        MOVE.L (A4)+,(A3)+
        MOVE.L (A4)+,(A3)+
        MOVE.L (A4)+,(A3)+
        MOVE.L (A4),(A3)+
        RTS
capture:
        .include "capture.i"
observed_msg:
        .byte "OBS raw_vmove_index",10,0
        .align 4
source:
        .long $40414243,$44454647,$48494a4b,$4c4d4e4f
        .long $50515253,$54555657,$58595a5b,$5c5d5e5f
        .long $60616263,$64656667,$68696a6b,$6c6d6e6f
        .long $70717273,$74757677,$78797a7b,$7c7d7e7f
        .long 0
target:
        .long 0,0,0,0,0
results:
        .for 112
        .long 0
        .endfor
results_end:
        .endsection
        .place code in ram
        .output "build/raw_vmove_index.hunk", format=hunk, sections=code
.endmodule
