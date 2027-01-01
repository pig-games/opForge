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
        ; Jump past each landing pad. Both exits go directly to the stores.
        ; A correct taken path adds 2+1. Fall-through writes 15.
BankCase .macro branch,reg,condition
        LEA initial,A0
        DATALDM (A0)+,D7,#0
        DATALDM (A0)+,D15,#0
        DATALDM (A0)+,D23,#0
        DATALDM (A0)+,D31,#0
        MOVEQ #0,D1
        MOVEQ #.condition,D2
        BRA.S test
        ADDQ.L #8,D1
        ADDQ.L #4,D1
taken:
        ADDQ.L #2,D1
        ADDQ.L #1,D1
        BRA.S done
        NOP
test:
        .branch .reg,taken
        MOVEQ #15,D1
done:
        DATASTM D7,#0,(A1)+
        DATASTM D15,#0,(A1)+
        DATASTM D23,#0,(A1)+
        DATASTM D31,#0,(A1)+
        MOVE.L D1,(A1)+
.endmacro
        .BankCase DBRA.L,D7,0
        .BankCase DBRA.L,D15,0
        .BankCase DBRA.L,D23,0
        .BankCase DBRA.L,D31,0
        .BankCase DBNE.L,D31,0
        .BankCase DBNE.L,D31,1
        LEA saved,A0
        DATALDM (A0)+,D15,#0
        DATALDM (A0)+,D23,#0
        DATALDM (A0)+,D31,#0
        .include "capture.i"
observed_msg:
        .byte "OBS counter_banks",10,0
        .align 4
saved:
        .long 0,0,0
initial:
        .long $00010000,$00020000,$00030000,$00040000
results:
        .long $a5a5a5a5
observed:
        .for 30
        .long $cccccccc
        .endfor
        .long $5a5a5a5a
results_end:
        .endsection
        .place code in ram
        .output "build/counter_banks.hunk", format=hunk, sections=code
.endmodule
