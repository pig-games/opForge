; Isolate one coordinate bit at a time, then the D1/D17 bank bit.
; All candidate X/Y integer parts are 0..15 and all strides are 9..16.
; Each read or write gets independent guarded A0 and A8 buffers.
Trial .macro first,second,axes
        BSR prepare
        .word .first,.second+Op,.axes
        BSR record
.endmacro
start:
        MOVEM.L D2-D7/A2-A6,-(SP)
        LEA saved,A0
        DATASTM D9,#4,(A0)+
        DATASTM D17,#4,(A0)+
        DATASTM D25,#4,(A0)+
        ADDRSTM A8,#1,(A0)+
        ADDRSTM A11,#0,(A0)+
        LEA observed,A5
        LEA points,A4
        .for 4
        ; Snapshot the unmodified registers and both textures first.
        BSR prepare
        BSR record
        .Trial $fe30,$4500,$3001
        .Trial $fe30,$4500,$3009
        .Trial $fe30,$4500,$b001
        .Trial $fe30,$4500,$b009
        .Trial $fe30,$4100,$3001
        .Trial $fe70,$4100,$3001
        LEA 8(A4),A4
        .endfor
        LEA saved,A0
        DATALDM (A0)+,D9,#4
        DATALDM (A0)+,D17,#4
        DATALDM (A0)+,D25,#4
        ADDRLDM (A0)+,A8,#1
        ADDRLDM (A0)+,A11,#0
        BRA capture
prepare:
        LEA seeds,A0
        DATALDM (A0)+,D1,#4
        DATALDM (A0)+,D9,#4
        DATALDM (A0)+,D17,#4
        DATALDM (A0)+,D25,#4
        ADDRLDM (A0)+,A9,#0
        ADDRLDM (A0)+,A11,#0
        MOVEA.L (A4),A1
        MOVEA.L 4(A4),A3
        LEA 4(A5),A0
        LEA 268(A5),A8
        RTS
record:
        ; Record offsets, never runtime addresses.
        SUBA.L A5,A0
        LEA (A8),A6
        SUBA.L A5,A6
        LEA 528(A5),A5
        DATASTM D1,#4,(A5)+
        DATASTM D9,#4,(A5)+
        DATASTM D17,#4,(A5)+
        DATASTM D25,#4,(A5)+
        MOVE.L A1,(A5)+
        MOVE.L A3,(A5)+
        ADDRSTM A9,#0,(A5)+
        ADDRSTM A11,#0,(A5)+
        MOVE.L A0,(A5)+
        MOVE.L A6,(A5)+
        RTS
capture:
        .include "capture.i"
observed_msg:
        .Message
        .align 4
saved:
        .for 18
        .long 0
        .endfor
points:
        .long 0,0
        .long $00050000,$00020000
        .long $000f0000,$00070000
        .long $00030000,$000f0000
seeds:
        ; D1-D5 and the corresponding groups in the other three banks.
        .long $0008007a,0,$00060011,16,$000a005e
        .long $0002007b,0,$00010012,13,$0004005f
        .long $000d007c,0,$00040013,11,$00060060
        .long $0007007d,0,$00080014,9,$000c0061
        .long $00090000,$000b0000
results:
        .long $a5a5a5a5
observed:
        .for 28
        .long $a5a5a5a5
        .Texture 0,$cccccccc
        .long $5a5a5a5a,$a5a5a5a5
        .Texture 128,$dddddddd
        .long $5a5a5a5a
        .for 26
        .long $cccccccc
        .endfor
        .endfor
        .long $5a5a5a5a
results_end:
