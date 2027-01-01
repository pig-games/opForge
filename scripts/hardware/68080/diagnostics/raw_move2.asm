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
        DATASTM D18,#0,(A0)+
        DATASTM D27,#0,(A0)+
        LEA observed,A1
        ; Vary the upper bits in both addresses. Never use them as pointers.
SetUp .macro seed,input
        LEA data_seeds,A0
        DATALDM (A0)+,D2,#1
        DATALDM (A0)+,D18,#0
        DATALDM (A0)+,D27,#0
        LEA .seed,A0
        MOVEA.L (A0)+,A2
        MOVEA.L (A0)+,A3
        LEA .input,A0
        MOVEA.L A0,A4
        MOVEQ #3,D0
        MOVE D0,CCR
.endmacro
Record .macro
        MOVE CCR,D1
        ANDI.L #$1f,D1
        SUBA.L A4,A0
        MOVE.L D1,(A1)+
        MOVE.L A0,(A1)+
        DATASTM D2,#1,(A1)+
        DATASTM D18,#0,(A1)+
        DATASTM D27,#0,(A1)+
        MOVE.L A2,(A1)+
        MOVE.L A3,(A1)+
.endmacro
        ; A40B selects A2/A3, A433 selects A2/D27, 248B selects D18/A3.
        ; In each group reverse the inputs, then repeat with different upper bits.
TestPair .macro first,second,negative,positive
        .SetUp seed0,.negative
        .word .first,.second
        .Record
        .SetUp seed0,.positive
        .word .first,.second
        .Record
        .SetUp seed1,.negative
        .word .first,.second
        .Record
        .SetUp seed1,.positive
        .word .first,.second
        .Record
.endmacro
        .TestPair $0e18,$a40b,input_B0,input_B1
        .TestPair $0e18,$a433,input_B0,input_B1
        .TestPair $0e18,$248b,input_B0,input_B1
        .TestPair $0e58,$a40b,input_W0,input_W1
        .TestPair $0e58,$a433,input_W0,input_W1
        .TestPair $0e58,$248b,input_W0,input_W1
        .TestPair $0e98,$a40b,input_L0,input_L1
        .TestPair $0e98,$a433,input_L0,input_L1
        .TestPair $0e98,$248b,input_L0,input_L1
        ; Independent sign-extension controls using sequential MOVEA.W.
        .SetUp seed0,input_W0
        MOVEA.W (A0)+,A2
        MOVEA.W (A0)+,A3
        .Record
        .SetUp seed0,input_W1
        MOVEA.W (A0)+,A2
        MOVEA.W (A0)+,A3
        .Record
        .SetUp seed1,input_W0
        MOVEA.W (A0)+,A2
        MOVEA.W (A0)+,A3
        .Record
        .SetUp seed1,input_W1
        MOVEA.W (A0)+,A2
        MOVEA.W (A0)+,A3
        .Record
        LEA saved,A0
        DATALDM (A0)+,D18,#0
        DATALDM (A0)+,D27,#0
        .include "capture.i"
observed_msg:
        .byte "OBS raw_move2",10,0
        .align 4
saved:
        .long 0,0
data_seeds:
        .long $81a5fe92,$12340000,$4afc0025,$a48abed3
seed0:
        .long $11223344,$55667788
seed1:
        .long $a1b2c344,$d5e6f788
input_B0:
        .long $81240000,$00000000
input_B1:
        .long $24810000,$00000000
input_W0:
        .long $80012442,$00000000
input_W1:
        .long $24428001,$00000000
input_L0:
        .long $80000001,$24424224
input_L1:
        .long $24424224,$80000001
results:
        .long $a5a5a5a5
observed:
        .for 320
        .long $cccccccc
        .endfor
        .long $5a5a5a5a
results_end:
        .endsection
        .place code in ram
        .output "build/raw_move2.hunk", format=hunk, sections=code
.endmodule
