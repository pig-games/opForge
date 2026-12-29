        ; AMMX 69/70. Read and write programs use the same fields, order
        ; and private 128-byte buffers. No address carries into another row.
Trial .macro prepare,first,second,axes
        BSR .prepare
        .word .first,.second+Op,.axes
        BSR record
.endmacro
Four .macro first,second
        .Trial setup,.first,.second,$c00b
        .Trial setup,.first,.second+$0800,$c00b
        .Trial setup,.first+$0040,.second,$c00b
        .Trial setup,.first+$0040,.second+$0800,$c00b
.endmacro
start:
        MOVEM.L D2-D7/A2-A6,-(SP)
        .SaveBanks
        LEA observed,A1
        ; 0–31. Cross both bases with four stride and four data banks.
        .Four $fe32,$5100
        .Four $fe32,$d100
        .Four $feb2,$5100
        .Four $feb2,$d100
        .Four $ff32,$5100
        .Four $ff32,$d100
        .Four $ffb2,$5100
        .Four $ffb2,$d100
        ; 32–39. Change just one input relative to row 16 or 0.
        .Trial zero_a12,$ff32,$5100,$c00b
        .Trial change_a12,$ff32,$5100,$c00b
        .Trial change_a4,$ff32,$5100,$c00b
        .Trial change_a3,$ff32,$5100,$c00b
        .Trial change_a11,$ff32,$5100,$c00b
        .Trial change_d5,$ff32,$5100,$c00b
        .Trial change_a12,$fe32,$5100,$c00b
        .Trial change_a4,$fe32,$5100,$c00b
        ; 40–41. Exchange the coordinate fields in the instruction.
        .Trial setup,$ff32,$5100,$b00c
        .Trial setup,$fe32,$5100,$b00c
        ; 42–43. Change only D17 high bits, then only its low byte.
        .Trial high_d17,$feb2,$5100,$c00b
        .Trial low_d17,$feb2,$5100,$c00b
        ; 44–47. Data D27,D19,D11,D3 with strides D5,D13,D21,D29.
        .Trial setup,$ff72,$5b00,$c00b
        .Trial setup,$ff72,$d300,$c00b
        .Trial setup,$ffb2,$5b00,$c00b
        .Trial setup,$ffb2,$d300,$c00b
        .RestoreBanks
        BRA capture
setup:
        LEA 4(A1),A2
        LEA 140(A1),A10
        LEA inputs,A0
        .LoadFields
        RTS
zero_a12:
        BSR setup
        LEA zero_y,A0
        ADDRLDM (A0),A12,#0
        RTS
change_a12:
        BSR setup
        LEA other_y,A0
        ADDRLDM (A0),A12,#0
        RTS
change_a4:
        BSR setup
        MOVEA.L #$00054000,A4
        RTS
change_a3:
        BSR setup
        MOVEA.L #$00068000,A3
        RTS
change_a11:
        BSR setup
        LEA other_x,A0
        ADDRLDM (A0),A11,#0
        RTS
change_d5:
        BSR setup
        MOVEQ #4,D5
        RTS
high_d17:
        BSR setup
        LEA other_high,A0
        DATALDM (A0),D17,#0
        RTS
low_d17:
        BSR setup
        LEA other_low,A0
        DATALDM (A0),D17,#0
        RTS
record:
        MOVEA.L A1,A0
        LEA 272(A1),A1
        .StoreFields
        MOVEA.L A2,A6
        SUBA.L A0,A6
        MOVE.L A6,(A1)+
        LEA (A10),A6
        SUBA.L A0,A6
        MOVE.L A6,(A1)+
        RTS
capture:
        .include "capture.i"
observed_msg:
        .Message
        .align 4
saved:
        .for 16
        .long 0
        .endfor
inputs:
        ; D1/D3/D4/D5 and bank aliases, then A3/A4/A5 and A11/A12/A13.
        .long $1122337a,$00078031,$00044000,$00000006
        .long $4455667b,$00028032,$00054000,$0000000d
        .long $7788997c,$00048033,$00064000,$0000000b
        .long $aabbcc7d,$00068034,$00074000,$00000009
        .long $00038000,$00024000,$00000004
        .long $00058000,$00034000,$00000007
zero_y:
        .long $00004000
other_y:
        .long $00054000
other_x:
        .long $00018000
other_high:
        .long $1234ab7c
other_low:
        .long $77889922
results:
        .long $a5a5a5a5
observed:
        .for 48
        .long $a5a5a5a5
        .Texture 0,$cccccccc
        .long $5a5a5a5a,$a5a5a5a5
        .Texture 128,$dddddddd
        .long $5a5a5a5a
        .for 24
        .long $cccccccc
        .endfor
        .endfor
        .long $5a5a5a5a
results_end:
