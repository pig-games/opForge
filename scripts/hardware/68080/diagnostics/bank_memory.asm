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
        LEA (A8),A5
        LEA saved,A0
        DATASTM D15,#0,(A0)+
        DATASTM D23,#0,(A0)+
        DATASTM D31,#0,(A0)+
        LEA observed,A1
        ; Each row contains an A0 slot and a distinct, valid A8 decoy.
Setup .macro offset,other
        LEA seeds,A0
        DATALDM (A0)+,D7,#0
        DATALDM (A0)+,D15,#0
        DATALDM (A0)+,D23,#0
        DATALDM (A0)+,D31,#0
        MOVE.L #$d356e29a,4(A1)
        MOVE.L #$3c9255e1,16(A1)
        LEA .offset(A1),A0
        LEA .other(A1),A8
        MOVEQ #$13,D6
        MOVE D6,CCR
.endmacro
Record .macro
        MOVE CCR,D1
        ANDI.L #$1f,D1
        LEA (A8),A2
        SUBA.L A1,A0
        SUBA.L A1,A2
        LEA 24(A1),A1
        MOVE.L D1,(A1)+
        MOVE.L A0,(A1)+
        MOVE.L A2,(A1)+
        DATASTM D7,#0,(A1)+
        DATASTM D15,#0,(A1)+
        DATASTM D23,#0,(A1)+
        DATASTM D31,#0,(A1)+
.endmacro
Both .macro op,reg,ea,offset,other
        .Setup .offset,.other
        .op .ea,.reg
        .Record
        .Setup .offset,.other
        .op .reg,.ea
        .Record
.endmacro
Modes .macro op,reg,offset,other
        .Both .op,.reg,(A0),4,16
        .Both .op,.reg,(A0)+,4,16
        .Both .op,.reg,-(A0),.offset,.other
.endmacro
AllBanks .macro op,offset,other
        .Modes .op,D7,.offset,.other
        .Modes .op,D15,.offset,.other
        .Modes .op,D23,.offset,.other
        .Modes .op,D31,.offset,.other
.endmacro
        .AllBanks MOVE.B,5,17
        .AllBanks MOVE.W,6,18
        .AllBanks MOVE.L,8,20
        LEA saved,A0
        DATALDM (A0)+,D15,#0
        DATALDM (A0)+,D23,#0
        DATALDM (A0)+,D31,#0
        LEA 0(A5),A8
        .include "capture.i"
observed_msg:
        .byte "OBS bank_memory",10,0
        .align 4
saved:
        .long 0,0,0
seeds:
        .long $80017f81,$06758001,$1234ff7f,$89ab0000
results:
        .long $a5a5a5a5
observed:
        .for 936
        .long $cccccccc
        .endfor
        .long $5a5a5a5a
results_end:
        .endsection
        .place code in ram
        .output "build/bank_memory.hunk", format=hunk, sections=code
.endmodule
