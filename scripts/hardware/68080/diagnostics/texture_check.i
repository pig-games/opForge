        ; Three input sets. Check the baseline before each 40-row block.
        ; The addressed byte stays in the corresponding 128-byte buffer.
Trial .macro first,second
        BSR prepare
        .word .first,.second+Op,$b00d
        BSR record
.endmacro
Four .macro first,second
        .Trial .first,.second
        .Trial .first,.second+$0800
        .Trial .first+$0040,.second
        .Trial .first+$0040,.second+$0800
.endmacro
MeasureSet .macro
        BSR prepare
        BSR record
        ; A6 then A14. D4, D12, D20, D28 select the stride.
        ; Cross each with D6, D14, D22, D30 in that order.
        .Four $fe36,$4600
        .Four $fe36,$c600
        .Four $feb6,$4600
        .Four $feb6,$c600
        .Four $ff36,$4600
        .Four $ff36,$c600
        .Four $ffb6,$4600
        .Four $ffb6,$c600
        ; D26, D18, D10, D2 in reverse bank order for each base.
        .Trial $fe76,$4a00
        .Trial $fe76,$c200
        .Trial $feb6,$4a00
        .Trial $feb6,$c200
        .Trial $ff76,$4a00
        .Trial $ff76,$c200
        .Trial $ffb6,$4a00
        .Trial $ffb6,$c200
.endmacro
start:
        MOVEM.L D2-D7/A2-A6,-(SP)
        LEA saved,A0
        DATASTM D10,#4,(A0)+
        DATASTM D18,#4,(A0)+
        DATASTM D26,#4,(A0)+
        ADDRSTM A11,#0,(A0)+
        ADDRSTM A12,#0,(A0)+
        ADDRSTM A13,#0,(A0)+
        ADDRSTM A14,#0,(A0)+
        LEA observed,A1
        LEA seeds,A2
        .MeasureSet
        LEA 104(A2),A2
        .MeasureSet
        LEA 104(A2),A2
        .MeasureSet
        LEA saved,A0
        DATALDM (A0)+,D10,#4
        DATALDM (A0)+,D18,#4
        DATALDM (A0)+,D26,#4
        ADDRLDM (A0)+,A11,#0
        ADDRLDM (A0)+,A12,#0
        ADDRLDM (A0)+,A13,#0
        ADDRLDM (A0)+,A14,#0
        BRA capture
prepare:
        LEA 4(A1),A6
        LEA 140(A1),A14
        MOVEA.L A2,A0
        DATALDM (A0)+,D2,#4
        DATALDM (A0)+,D10,#4
        DATALDM (A0)+,D18,#4
        DATALDM (A0)+,D26,#4
        ADDRLDM (A0)+,A3,#0
        ADDRLDM (A0)+,A4,#0
        ADDRLDM (A0)+,A5,#0
        ADDRLDM (A0)+,A11,#0
        ADDRLDM (A0)+,A12,#0
        ADDRLDM (A0)+,A13,#0
        RTS
record:
        MOVEA.L A1,A0
        LEA 272(A1),A1
        DATASTM D2,#4,(A1)+
        DATASTM D10,#4,(A1)+
        DATASTM D18,#4,(A1)+
        DATASTM D26,#4,(A1)+
        ADDRSTM A3,#0,(A1)+
        ADDRSTM A4,#0,(A1)+
        ADDRSTM A5,#0,(A1)+
        ADDRSTM A11,#0,(A1)+
        ADDRSTM A12,#0,(A1)+
        ADDRSTM A13,#0,(A1)+
        SUBA.L A0,A6
        MOVE.L A6,(A1)+
        LEA (A14),A6
        SUBA.L A0,A6
        MOVE.L A6,(A1)+
        RTS
capture:
        .include "capture.i"
observed_msg:
        .Message
        .align 4
saved:
        .for 19
        .long 0
        .endfor
seeds:
        ; D2-D6 plus three banks. Then A3-A5 and A11-A13.
        ; Seed 0
        .long $3c454e7c,$0007a000,$00000003,$00026000,$20314278
        .long $434a517d,$0003a000,$00000006,$00056000,$27364579
        .long $4a4f547e,$0001a000,$00000005,$00036000,$2e3b487a
        .long $5154577f,$0006a000,$00000009,$00076000,$35404b7b
        .long $0004a000,$0000000c,$00066000
        .long $0005a000,$00000007,$00016000
        ; Seed 1
        .long $746d667f,$0004a000,$0000000d,$00036000,$58595a7b
        .long $7b726978,$0006a000,$0000000e,$00046000,$5f5e5d7c
        .long $82776c79,$0005a000,$00000004,$00056000,$6663607d
        .long $897c6f7a,$0003a000,$0000000b,$00076000,$6d68637e
        .long $0007a000,$00000003,$00026000
        .long $0001a000,$0000000a,$00066000
        ; Seed 2
        .long $ac957e7a,$0004a000,$00000009,$00066000,$9081727e
        .long $b39a817b,$0002a000,$00000003,$00036000,$9786757f
        .long $ba9f847c,$0005a000,$0000000a,$00076000,$9e8b7878
        .long $c1a4877d,$0006a000,$00000008,$00046000,$a5907b79
        .long $0003a000,$00000007,$00016000
        .long $0007a000,$0000000b,$00026000
results:
        .long $a5a5a5a5
observed:
        .for 123
        .long $a5a5a5a5
        .Texture 0,$cccccccc
        .long $5a5a5a5a,$a5a5a5a5
        .Texture 128,$dddddddd
        .long $5a5a5a5a
        .for 28
        .long $cccccccc
        .endfor
        .endfor
        .long $5a5a5a5a
results_end:
