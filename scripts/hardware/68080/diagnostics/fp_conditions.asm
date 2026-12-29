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
        ; Save each touched FP register. FP2 and FP17 are distinct bank controls.
        LEA saved,A0
        FSTORE.D FP1,(A0)+
        FSTORE.D FP2,(A0)+
        FSTORE.D FP17,(A0)+
        FSTORE.D FP18,(A0)+
        LEA initial,A0
        FLOAD.D (A0)+,FP1
        FLOAD.D (A0)+,FP2
        FLOAD.D (A0)+,FP17
        FLOAD.D (A0)+,FP18
        LEA eight,A0
        LEA observed,A1
        ; D1 records which of the four adds executed.
RecordBranch .macro branch
        .branch D7,taken
        ADDQ.L #8,D1
        ADDQ.L #4,D1
taken:
        ADDQ.L #2,D1
        ADDQ.L #1,D1
        MOVE.L D7,(A1)+
        MOVE.L D1,(A1)+
.endmacro
Compare .macro branch
        MOVE.L #$00010000,D7
        MOVEQ #0,D1
        FCMP FP1,FP18
        .RecordBranch .branch
        MOVE.L #$00010000,D7
        MOVEQ #0,D1
        FCMP FP18,FP1
        .RecordBranch .branch
        MOVE.L #$00010000,D7
        MOVEQ #0,D1
        FCMP.D (A0),FP18
        .RecordBranch .branch
.endmacro
        ; Positive, negative, equal for each condition. All operands are finite.
        .Compare FDBF.L
        .Compare FDBEQ.L
        .Compare FDBOGT.L
        .Compare FDBOGE.L
        .Compare FDBOLT.L
        .Compare FDBOLE.L
        .Compare FDBOGL.L
        .Compare FDBOR.L
        .Compare FDBUN.L
        .Compare FDBUEQ.L
        .Compare FDBUGT.L
        .Compare FDBUGE.L
        .Compare FDBULT.L
        .Compare FDBULE.L
        .Compare FDBNE.L
        .Compare FDBT.L
        .Compare FDBSF.L
        .Compare FDBSEQ.L
        .Compare FDBGT.L
        .Compare FDBGE.L
        .Compare FDBLT.L
        .Compare FDBLE.L
        .Compare FDBGL.L
        .Compare FDBGLE.L
        .Compare FDBNGLE.L
        .Compare FDBNGL.L
        .Compare FDBNLE.L
        .Compare FDBNLT.L
        .Compare FDBNGE.L
        .Compare FDBNGT.L
        .Compare FDBSNE.L
        .Compare FDBST.L
        .Compare FDBRA.L
        LEA zero,A0
TestValue .macro branch
        MOVE.L #$00010002,D7
        MOVEQ #0,D1
        FTST FP18
        .RecordBranch .branch
        MOVE.L #$00010002,D7
        MOVEQ #0,D1
        FTST FP2
        .RecordBranch .branch
        MOVE.L #$00010002,D7
        MOVEQ #0,D1
        FTST.D (A0)
        .RecordBranch .branch
.endmacro
        .TestValue FDBGT
        .TestValue FDBLT.W
        .TestValue FDBEQ.L
        FSTORE.D FP1,(A1)+
        FSTORE.D FP2,(A1)+
        FSTORE.D FP17,(A1)+
        FSTORE.D FP18,(A1)+
        LEA saved,A0
        FLOAD.D (A0)+,FP1
        FLOAD.D (A0)+,FP2
        FLOAD.D (A0)+,FP17
        FLOAD.D (A0)+,FP18
        .include "capture.i"
observed_msg:
        .byte "OBS fp_conditions",10,0
        .align 4
saved:
        .for 8
        .long 0
        .endfor
initial:
        .long $40000000,$00000000
        .long $bff00000,$00000000
        .long $40300000,$00000000
eight:
        .long $40200000,$00000000
zero:
        .long 0,0
results:
        .long $a5a5a5a5
observed:
        .for 224
        .long $cccccccc
        .endfor
        .long $5a5a5a5a
results_end:
        .endsection
        .place code in ram
        .output "build/fp_conditions.hunk", format=hunk, sections=code
.endmodule
