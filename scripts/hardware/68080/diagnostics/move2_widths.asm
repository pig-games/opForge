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
        ; The addresses in A2/A3 are test data and are never dereferenced.
SeedPair .macro
        LEA initial,A0
        DATALDM (A0)+,D2,#1
        DATALDM (A0)+,D18,#0
        DATALDM (A0)+,D27,#0
        MOVEA.L (A0)+,A2
        MOVEA.L (A0)+,A3
        MOVEQ #$13,D0
.endmacro
Record .macro
        MOVE CCR,D1
        ANDI.L #$1f,D1
        SUBA.L A4,A0
        LEA 12(A1),A1
        MOVE.L D1,(A1)+
        MOVE.L A0,(A1)+
        DATASTM D2,#1,(A1)+
        DATASTM D18,#0,(A1)+
        DATASTM D27,#0,(A1)+
        MOVE.L A2,(A1)+
        MOVE.L A3,(A1)+
.endmacro
LoadPair .macro op,left,right,input
        .SeedPair
        LEA .input,A0
        MOVEA.L A0,A4
        MOVE D0,CCR
        .op (A0)+,.pair(.left,.right)
        .Record
.endmacro
PairCases .macro op,left,right,neg,zero,pos
        .LoadPair .op,.left,.right,.neg
        .LoadPair .op,.left,.right,.zero
        .LoadPair .op,.left,.right,.pos
        .SeedPair
        MOVEA.L A1,A0
        MOVEA.L A0,A4
        MOVE D0,CCR
        .op .pair(.left,.right),(A0)+
        .Record
.endmacro
        ; Use D pairs for bytes. For words and longs also vary address members.
        .PairCases MOVE2.B,D2,D3,input_B0,input_B1,input_B2
        .PairCases MOVE2.B,D18,D27,input_B0,input_B1,input_B2
        .PairCases MOVE2.W,D2,D3,input_W0,input_W1,input_W2
        .PairCases MOVE2.W,D18,D27,input_W0,input_W1,input_W2
        .PairCases MOVE2.W,A2,D27,input_W0,input_W1,input_W2
        .PairCases MOVE2.W,D18,A3,input_W0,input_W1,input_W2
        .PairCases MOVE2.W,A2,A3,input_W0,input_W1,input_W2
        .PairCases MOVE2.L,D2,D3,input_L0,input_L1,input_L2
        .PairCases MOVE2.L,D18,D27,input_L0,input_L1,input_L2
        .PairCases MOVE2.L,A2,D27,input_L0,input_L1,input_L2
        .PairCases MOVE2.L,D18,A3,input_L0,input_L1,input_L2
        .PairCases MOVE2.L,A2,A3,input_L0,input_L1,input_L2
        LEA saved,A0
        DATALDM (A0)+,D18,#0
        DATALDM (A0)+,D27,#0
        .include "capture.i"
observed_msg:
        .byte "OBS move2_widths",10,0
        .align 4
saved:
        .long 0,0
initial:
        .long $81a5fe92,$12340000,$4afc0025,$a48abed3,$909096b4,$00000000
input_B0:
        .long $81000000,$00000000
input_B1:
        .long $00240000,$00000000
input_B2:
        .long $24810000,$00000000
input_W0:
        .long $80010000,$00000000
input_W1:
        .long $00002442,$00000000
input_W2:
        .long $24428001,$00000000
input_L0:
        .long $80000001,$00000000
input_L1:
        .long $00000000,$24424224
input_L2:
        .long $24424224,$80000001
results:
        .long $a5a5a5a5
observed:
        .for 528
        .long $cccccccc
        .endfor
        .long $5a5a5a5a
results_end:
        .endsection
        .place code in ram
        .output "build/move2_widths.hunk", format=hunk, sections=code
.endmodule
