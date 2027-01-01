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
        VSTOREM V8,#0,(A0)+
        VSTOREM V24,#0,(A0)+
        LEA observed,A1
        ; D0 and D1 detect whether each following word actually executed.
        ; D2 and D3 detect accidental execution of W/L immediate data.
SetMarkers .macro
        LEA decoys,A0
        VLOADM (A0)+,V8,#0
        VLOADM (A0)+,V24,#0
        LEA source,A0
        MOVE.L (A0),D7
        MOVEQ #-1,D0
        MOVEQ #-2,D1
        MOVEQ #-3,D2
        MOVEQ #-4,D3
.endmacro
RecordMarkers .macro
        VSTOREM V8,#0,(A1)+
        VSTOREM V24,#0,(A1)+
        MOVE.L D0,(A1)+
        MOVE.L D1,(A1)+
        MOVE.L D2,(A1)+
        MOVE.L D3,(A1)+
.endmacro
        ; Each long pair starts at both even offsets modulo four.
        ; The immediate and the following MOVEQs vary independently.
LongPair .macro first,high,low,mark0,mark1,pad=0
        .SetMarkers
        .if .pad
        NOP
        .endif
        .word .first,$8801,.high,.low
        .word .mark0,.mark1
        .RecordMarkers
        .SetMarkers
        .word .first,$8801,.high,.low
        .word .mark0,.mark1
        .RecordMarkers
.endmacro
        ; FE3C selects V8 and FE7C selects V24.
        .LongPair $fe3c,$7411,$7622,$7001,$7202,1
        .LongPair $fe3c,$7411,$7622,$7013,$7224
        .LongPair $fe3c,$7444,$7655,$7001,$7202
        .LongPair $fe3c,$7444,$7655,$7013,$7224
        .LongPair $fe7c,$7411,$7622,$7001,$7202
        .LongPair $fe7c,$7411,$7622,$7013,$7224
        .LongPair $fe7c,$7444,$7655,$7001,$7202
        .LongPair $fe7c,$7444,$7655,$7013,$7224
        ; Byte and word immediates use one extension word.
ShortPair .macro first,second,imm,mark0,mark1,pad=1
        .SetMarkers
        .if .pad
        NOP
        .endif
        .word .first,.second,.imm
        .word .mark0,.mark1
        .RecordMarkers
        .SetMarkers
        NOP
        .word .first,.second,.imm
        .word .mark0,.mark1
        .RecordMarkers
.endmacro
        .ShortPair $fe3c,$4801,$003c,$7001,$7202,0
        .ShortPair $fe7c,$4801,$0000,$7013,$7224
        .ShortPair $fe3c,$c801,$7411,$7001,$7202
        .ShortPair $fe7c,$c801,$7444,$7013,$7224
        ; Register and indirect controls read the same long as the first case.
LongControl .macro first
        .SetMarkers
        NOP
        .word .first,$8801
        .word $7013,$7224
        .RecordMarkers
.endmacro
        .LongControl $fe07 ; SPLATL D7,V8
        .LongControl $fe10 ; SPLATL (A0),V8
        .LongControl $fe47 ; SPLATL D7,V24
        .LongControl $fe50 ; SPLATL (A0),V24
        LEA saved,A0
        VLOADM (A0)+,V8,#0
        VLOADM (A0)+,V24,#0
        .include "capture.i"
observed_msg:
        .byte "OBS raw_splat",10,0
        .align 4
saved:
        .for 8
        .long 0
        .endfor
source:
        .long $74117622,$74447655,$a5a5a5a5,$5a5a5a5a
decoys:
        .long $08080808,$08080808,$08080808,$08080808
        .long $24242424,$24242424,$24242424,$24242424
results:
        .long $a5a5a5a5
observed:
        .for 336
        .long $cccccccc
        .endfor
        .long $5a5a5a5a
results_end:
        .endsection
        .place code in ram
        .output "build/raw_splat.hunk", format=hunk, sections=code
.endmodule
