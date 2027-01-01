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
        DATASTM D15,#0,(A0)+
        DATASTM D23,#0,(A0)+
        DATASTM D31,#0,(A0)+
        LEA observed,A1
        ; Reserve eight bytes for each possible store, regardless of the EA delta.
Seed .macro
        LEA seeds,A0
        DATALDM (A0)+,D7,#0
        DATALDM (A0)+,D15,#0
        DATALDM (A0)+,D23,#0
        DATALDM (A0)+,D31,#0
        MOVEQ #$13,D6
.endmacro
Record .macro
        MOVE CCR,D1
        ANDI.L #$1f,D1
        SUBA.L A4,A0
        LEA 8(A1),A1
        MOVE.L D1,(A1)+
        MOVE.L A0,(A1)+
        DATASTM D7,#0,(A1)+
        DATASTM D15,#0,(A1)+
        DATASTM D23,#0,(A1)+
        DATASTM D31,#0,(A1)+
.endmacro
Memory .macro op,reg,input
        .Seed
        LEA .input,A0
        MOVEA.L A0,A4
        MOVE D6,CCR
        .op (A0)+,.reg
        .Record
        .Seed
        MOVEA.L A1,A0
        MOVEA.L A0,A4
        MOVE D6,CCR
        .op .reg,(A0)+
        .Record
.endmacro
Triple .macro op,reg,input,other
        .Memory .op,.reg,.input
        .Seed
        MOVEA.L A0,A4
        MOVE D6,CCR
        .op .reg,.other
        .Record
.endmacro
AllBanks .macro op
        .Triple .op,D7,input0,D15
        .Triple .op,D15,input1,D23
        .Triple .op,D23,input2,D31
        .Triple .op,D31,input3,D7
.endmacro
        .AllBanks MOVS.B
        .AllBanks MOVS.W
        .AllBanks MOVZ.B
        .AllBanks MOVZ.W
        .AllBanks MOVEX.W
        .AllBanks MOVEX.L
        .Memory MOVEH.W,D7,input0
        .Memory MOVEH.W,D15,input1
        .Memory MOVEH.W,D23,input2
        .Memory MOVEH.W,D31,input3
        LEA saved,A0
        DATALDM (A0)+,D15,#0
        DATALDM (A0)+,D23,#0
        DATALDM (A0)+,D31,#0
        .include "capture.i"
observed_msg:
        .byte "OBS scalar_transfers",10,0
        .align 4
saved:
        .long 0,0,0
seeds:
        .long $80017f81,$06758001,$1234ff7f,$89ab0000
input0:
        .long $817f02d4
input1:
        .long $008ac2e0
input2:
        .long $7fc08010
input3:
        .long $00003581
results:
        .long $a5a5a5a5
observed:
        .for 640
        .long $cccccccc
        .endfor
        .long $5a5a5a5a
results_end:
        .endsection
        .place code in ram
        .output "build/scalar_transfers.hunk", format=hunk, sections=code
.endmodule
