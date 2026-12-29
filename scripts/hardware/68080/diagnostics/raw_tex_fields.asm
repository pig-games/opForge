.module main
; Read-only TEX field controls. Every candidate base contains 128 bytes.
        .cpu 68080
        .fpu 68080
        .region ram, $0000, $ffff
        .section code, kind=code
SysBase = 4
OpenLibrary = -552
CloseLibrary = -414
PutStr = -948
        .include "texture_fields.i"
start:
        MOVEM.L D2-D7/A2-A6,-(SP)
        .SaveBanks
        LEA lower,A2
        LEA upper,A0
        LEA 0(A0),A10
        LEA observed,A1
        ; AMMX 69. Confirmed mode 110, both coordinate selectors set.
        ; Hold A3/A4 fixed within each group. Vary only the selector bits.
        ; W1 bit 6 and W2 bit 11 choose D1, D9, D17 or D25.
Four .macro source,first,second
        BSR .source
        .word .first,.second,$c00b
        BSR snapshot
        BSR .source
        .word .first,.second+$0800,$c00b
        BSR snapshot
        BSR .source
        .word .first+$0040,.second,$c00b
        BSR snapshot
        BSR .source
        .word .first+$0040,.second+$0800,$c00b
        BSR snapshot
.endmacro
Matrix .macro source
        ; First capture all inputs. Reset them for every operation.
        BSR .source
        BSR snapshot
        ; A2 then A10, each with D5, D13, D21 and D29 as stride.
        .Four .source,$fe32,$513e
        .Four .source,$fe32,$d13e
        .Four .source,$feb2,$513e
        .Four .source,$feb2,$d13e
        .Four .source,$ff32,$513e
        .Four .source,$ff32,$d13e
        .Four .source,$ffb2,$513e
        .Four .source,$ffb2,$d13e
.endmacro
        .Matrix seed0
        .Matrix seed1
        .Matrix seed2
        .RestoreBanks
        BRA capture
seed0:
        LEA inputs0,A0
        BRA load_inputs
seed1:
        LEA inputs1,A0
        BRA load_inputs
seed2:
        LEA inputs2,A0
load_inputs:
        .LoadFields
        RTS
snapshot:
        .StoreFields
        LEA lower,A0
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
        .byte "OBS raw_tex_fields",10,0
        .align 4
saved:
        .for 16
        .long 0
        .endfor
        ; Each D bank supplies destination marker, X, Y, stride.
        ; Two more triples supply X, Y and stride for A3-A5 and A11-A13.
        ; The three sets distinguish 216 address formulas and six X-only cases.
inputs0:
        .long $1122337a,$00078000,$00044000,$00000006
        .long $4455667b,$00028000,$00054000,$0000000d
        .long $7788997c,$00048000,$00064000,$0000000b
        .long $aabbcc7d,$00068000,$00074000,$00000009
        .long $00038000,$00024000,$00000004
        .long $00058000,$00034000,$00000007
inputs1:
        .long $2345677a,$00018000,$00044000,$00000008
        .long $89abcd7b,$00028000,$00054000,$00000003
        .long $c0ffee7c,$00038000,$00064000,$00000005
        .long $0123457d,$00078000,$00014000,$00000002
        .long $00058000,$00024000,$0000000a
        .long $00068000,$00034000,$0000000e
inputs2:
        .long $1234567a,$00048000,$00034000,$00000006
        .long $56789a7b,$00038000,$00074000,$0000000b
        .long $9abcde7c,$00018000,$00014000,$0000000a
        .long $def0127d,$00028000,$00024000,$00000005
        .long $00058000,$00054000,$00000009
        .long $00068000,$00064000,$00000003
lower:
        .for i in 0..=127
        .byte i
        .endfor
upper:
        .for i in 128..=255
        .byte i
        .endfor
results:
        .long $a5a5a5a5
observed:
        ; Three groups of 33 records, 24 longs each.
        .for 3*33*24
        .long $cccccccc
        .endfor
        .long $5a5a5a5a
results_end:
        .endsection
        .place code in ram
        .output "build/raw_tex_fields.hunk", format=hunk, sections=code
.endmodule
