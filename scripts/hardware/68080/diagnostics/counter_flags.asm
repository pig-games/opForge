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
        ; Five CCR seeds distinguish all 16 conditions. Both exits sample
        ; CCR before any flag-changing marker or output instruction.
RunCounter .macro branch,reg,flags
        DATALDM (A0),D31,#0
        MOVE.L #$00010000,D7
        MOVEQ #0,D1
        MOVEQ #0,D3
        MOVEQ #.flags,D2
        MOVE D2,CCR
        .branch .reg,taken
        MOVE CCR,D3
        MOVEQ #1,D1
        BRA.S record
taken:
        MOVE CCR,D3
record:
        ANDI.L #$1f,D3
        MOVE.L D7,(A1)+
        DATASTM D31,#0,(A1)+
        MOVE.L D1,(A1)+
        MOVE.L D3,(A1)+
.endmacro
Sweep .macro branch,reg
        .RunCounter .branch,.reg,16
        .RunCounter .branch,.reg,1
        .RunCounter .branch,.reg,2
        .RunCounter .branch,.reg,4
        .RunCounter .branch,.reg,8
.endmacro
        LEA saved,A0
        DATASTM D31,#0,(A0)
        LEA initial,A0
        LEA observed,A1
        .Sweep DBT.L,D7
        .Sweep DBF.L,D7
        .Sweep DBRA.L,D7
        .Sweep DBHI.L,D7
        .Sweep DBLS.L,D7
        .Sweep DBCC.L,D7
        .Sweep DBHS.L,D7
        .Sweep DBCS.L,D7
        .Sweep DBLO.L,D7
        .Sweep DBNE.L,D7
        .Sweep DBEQ.L,D7
        .Sweep DBVC.L,D7
        .Sweep DBVS.L,D7
        .Sweep DBPL.L,D7
        .Sweep DBMI.L,D7
        .Sweep DBGE.L,D7
        .Sweep DBLT.L,D7
        .Sweep DBGT.L,D7
        .Sweep DBLE.L,D7
        .Sweep DBNE,D31
        .Sweep DBNE.W,D31
        .Sweep DBNE.L,D31
        LEA saved,A0
        DATALDM (A0),D31,#0
        .include "capture.i"
observed_msg:
        .byte "OBS counter_flags",10,0
        .align 4
saved:
        .long 0
initial:
        .long $00040000
results:
        .long $a5a5a5a5
observed:
        .for 440
        .long $cccccccc
        .endfor
        .long $5a5a5a5a
results_end:
        .endsection
        .place code in ram
        .output "build/counter_flags.hunk", format=hunk, sections=code
.endmodule
