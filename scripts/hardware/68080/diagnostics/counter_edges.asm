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
        LEA observed,A1
        ; D1 accumulates 8+4+2+1 on fall-through, 2+1 at the target.
        ; All targets lie ahead of the test. No loops or privileged state.
RecordPath .macro branch
        .branch D0,taken
        ADDQ.L #8,D1
        ADDQ.L #4,D1
taken:
        ADDQ.L #2,D1
        ADDQ.L #1,D1
        MOVE.L D0,(A1)+
        MOVE.L D1,(A1)+
.endmacro
Edge .macro branch,value,condition=-1
        MOVE.L #.value,D0
        MOVEQ #0,D1
        .if .condition >= 0
        MOVEQ #.condition,D2
        .endif
        .RecordPath .branch
.endmacro
FpEdge .macro branch,value,seed
        MOVE.L #.value,D0
        MOVEQ #0,D1
        LEA .seed,A0
        FTST.D (A0)
        .RecordPath .branch
.endmacro
        .Edge DBRA,0
        .Edge DBRA.L,0
        .Edge DBRA,1
        .Edge DBRA.L,1
        .Edge DBRA,$10000
        .Edge DBRA.L,$10000
        .Edge DBNE,$10000,0
        .Edge DBNE.L,$10000,0
        .Edge DBNE,$10000,1
        .Edge DBNE.L,$10000,1

        .FpEdge FDBNE,0,zero
        .FpEdge FDBNE.L,0,zero
        .FpEdge FDBNE,1,zero
        .FpEdge FDBNE.L,1,zero
        .FpEdge FDBNE,$10000,zero
        .FpEdge FDBNE.L,$10000,zero
        .FpEdge FDBNE,$10000,one
        .FpEdge FDBNE.L,$10000,one
        .include "capture.i"
observed_msg:
        .byte "OBS counter_edges",10,0
        .align 4
zero:
        .long $00000000,$00000000
one:
        .long $3ff00000,$00000000
results:
        .long $a5a5a5a5
observed:
        .for 36
        .long $cccccccc
        .endfor
        .long $5a5a5a5a
results_end:
        .endsection
        .place code in ram
        .output "build/counter_edges.hunk", format=hunk, sections=code
.endmodule
