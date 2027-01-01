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
        VSTOREM V2,#0,(A0)
        LEA source,A0
        LEA results,A3
        MOVEQ #4,D3
        ; D3.W scales 1, 2, 4 and 8. Expected offsets 4, 8, 16, 32.
        BSR setup
        .word $0ef0,$5411,$3000
        BSR record
        BSR setup
        .word $0ef0,$5411,$3200
        BSR record
        BSR setup
        .word $0ef0,$5411,$3400
        BSR record
        BSR setup
        .word $0ef0,$5411,$3600
        BSR record
        ; Same scale 4 with zero index, then D3=2.
        MOVEQ #0,D3
        BSR setup
        .word $0ef0,$5411,$3400
        BSR record
        MOVEQ #2,D3
        BSR setup
        .word $0ef0,$5411,$3400
        BSR record
        ; D3=4 plus brief displacement 4. Then advance the base 16 with d8 back to zero.
        MOVEQ #4,D3
        BSR setup
        .word $0ef0,$5411,$3404
        BSR record
        LEA 16(A0),A0
        BSR setup
        .word $0ef0,$5411,$3400
        BSR record
        BSR setup
        .word $0ee8,$5411,$0010
        BSR record
        ; Independent ordinary V2 stores after d16 and indexed loads.
        LEA source,A0
        BSR setup
        .word $0ee8,$5402,$0010,$0ec2,$5411
        BSR record
        BSR setup
        .word $0ef0,$5402,$3400,$0ec2,$5411
        BSR record
        LEA saved,A0
        VLOADM (A0),V2,#0
        BRA capture
setup:
        LEA 20(A3),A1
        MOVEA.L A0,A2
        MOVEQ #$15,D0
        MOVE D0,CCR
        RTS
record:
        MOVE CCR,D0
        ANDI.L #$1f,D0
        MOVE.L D0,(A3)
        MOVE.L D3,4(A3)
        LEA source,A4
        MOVE.L A4,D0
        MOVE.L A0,D1
        SUB.L D0,D1
        MOVE.L D1,8(A3)
        LEA 20(A3),A4
        MOVE.L A4,D0
        MOVE.L A1,D1
        SUB.L D0,D1
        MOVE.L D1,12(A3)
        MOVEA.L A2,A0
        LEA 40(A3),A3
        RTS
capture:
        .include "capture.i"
observed_msg:
        .byte "OBS raw_vmove_sweep",10,0
        .align 4
saved:
        .long 0,0,0,0
source:
        .long $40414243,$44454647,$48494a4b,$4c4d4e4f
        .long $50515253,$54555657,$58595a5b,$5c5d5e5f
        .long $60616263,$64656667,$68696a6b,$6c6d6e6f
        .long $70717273,$74757677,$78797a7b,$7c7d7e7f
results:
        .for 11
        .long 0,0,0,0,$a5a5a5a5
        .long $cccccccc,$cccccccc,$cccccccc,$cccccccc,$5a5a5a5a
        .endfor
results_end:
        .endsection
        .place code in ram
        .output "build/raw_vmove_sweep.hunk", format=hunk, sections=code
.endmodule
