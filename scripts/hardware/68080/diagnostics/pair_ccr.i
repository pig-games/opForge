        .region ram, $0000, $ffff
        .section code, kind=code
SysBase = 4
OpenLibrary = -552
CloseLibrary = -414
PutStr = -948
FirstTrial .macro
        BSR prepare
        MOVEQ #0,D0
        MOVE D0,CCR
.endmacro
SecondTrial .macro
        BSR record_pair
        LEA -12(A0),A0
        BSR prepare
        MOVEQ #31,D0
        MOVE D0,CCR
.endmacro
start:
        MOVEM.L D2-D7/A2-A6,-(SP)
        LEA saved,A2
        DATASTM D9,#0,(A2)+
        DATASTM D10,#0,(A2)+
        DATASTM D11,#0,(A2)+
        DATASTM D17,#0,(A2)+
        DATASTM D18,#0,(A2)+
        DATASTM D19,#0,(A2)+
        DATASTM D25,#0,(A2)+
        DATASTM D26,#0,(A2)+
        DATASTM D27,#0,(A2)+
        LEA observed,A1
        LEA seeds,A0
        .Trials
        LEA saved,A2
        DATALDM (A2)+,D9,#0
        DATALDM (A2)+,D10,#0
        DATALDM (A2)+,D11,#0
        DATALDM (A2)+,D17,#0
        DATALDM (A2)+,D18,#0
        DATALDM (A2)+,D19,#0
        DATALDM (A2)+,D25,#0
        DATALDM (A2)+,D26,#0
        DATALDM (A2)+,D27,#0
        BRA capture
prepare:
        MOVEQ #13,D1
        MOVEQ #2,D2
        MOVEQ #23,D3
        LEA decoys,A2
        DATALDM (A2)+,D9,#0
        DATALDM (A2)+,D10,#0
        DATALDM (A2)+,D11,#0
        DATALDM (A2)+,D18,#0
        DATALDM (A2)+,D25,#0
        DATALDM (A2)+,D27,#0
        DATALDM (A0)+,D17,#0
        DATALDM (A0)+,D26,#0
        DATALDM (A0)+,D19,#0
        RTS
record_pair:
        ; BSR preserves CCR. Sample before storing any other value.
        MOVE CCR,D0
        ANDI.L #$1f,D0
        MOVE.L D0,(A1)+
        MOVE.L D1,(A1)+
        MOVE.L D2,(A1)+
        MOVE.L D3,(A1)+
        DATASTM D9,#0,(A1)+
        DATASTM D10,#0,(A1)+
        DATASTM D11,#0,(A1)+
        DATASTM D17,#0,(A1)+
        DATASTM D18,#0,(A1)+
        DATASTM D19,#0,(A1)+
        DATASTM D25,#0,(A1)+
        DATASTM D26,#0,(A1)+
        DATASTM D27,#0,(A1)+
        RTS
capture:
        .include "capture.i"
observed_msg:
        .Message
        .align 4
saved:
        .for 9
        .long 0
        .endfor
decoys:
        .long 17,3,31,4,19,43
seeds:
        .Seeds
results:
        .long $a5a5a5a5
observed:
        .for Rows * 13
        .long $cccccccc
        .endfor
        .long $5a5a5a5a
results_end:
        .endsection
        .place code in ram
