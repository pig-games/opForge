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
        FSTORE.D FP1,(A0)+
        FSTORE.D FP2,(A0)+
        FSTORE.D FP8,(A0)+
        FSTORE.D FP17,(A0)+
        FSTORE.D FP18,(A0)+
        FSTORE.D FP24,(A0)+
        LEA initial,A0
        FLOAD.D (A0)+,FP1
        FLOAD.D (A0)+,FP2
        FLOAD.D (A0)+,FP8
        FLOAD.D (A0)+,FP17
        FLOAD.D (A0)+,FP18
        FLOAD.D (A0)+,FP24
        LEA observed,A1
        ; Each pair records FP24 then FP8, even when only one changes.
RecordPair .macro
        FSTORE.D FP24,(A1)+
        FSTORE.D FP8,(A1)+
.endmacro
        FSUB FP1,FP18,FP24
        .RecordPair
        FSUB FP18,FP1,FP8
        .RecordPair
        FDIV FP1,FP18,FP24
        .RecordPair
        FDIV FP18,FP1,FP8
        .RecordPair
        FSQRT FP2,FP24
        .RecordPair
        FNEG FP1,FP8
        .RecordPair
        FABS FP17,FP24
        .RecordPair
        FINTRZ FP17,FP8
        .RecordPair
        LEA two,A0
        FSUB.D (A0),FP18,FP24
        .RecordPair
        FDIV.D (A0),FP18,FP8
        .RecordPair
        LEA nine,A0
        FSQRT.D (A0),FP24
        .RecordPair
        FNEG.D (A0),FP8
        .RecordPair
        LEA negative,A0
        FABS.D (A0),FP24
        .RecordPair
        FINTRZ.D (A0),FP8
        .RecordPair
        ; Confirm source registers and their opposite banks.
        FSTORE.D FP1,(A1)+
        FSTORE.D FP2,(A1)+
        FSTORE.D FP17,(A1)+
        FSTORE.D FP18,(A1)+
        LEA saved,A0
        FLOAD.D (A0)+,FP1
        FLOAD.D (A0)+,FP2
        FLOAD.D (A0)+,FP8
        FLOAD.D (A0)+,FP17
        FLOAD.D (A0)+,FP18
        FLOAD.D (A0)+,FP24
        .include "capture.i"
observed_msg:
        .byte "OBS fp_math",10,0
        .align 4
saved:
        .for 12
        .long 0
        .endfor
initial:
two:
        .long $40000000,$00000000
nine:
        .long $40220000,$00000000
        .long $402a0000,$00000000
negative:
        .long $c00e0000,$00000000
        .long $40200000,$00000000
        .long $c0160000,$00000000
results:
        .long $a5a5a5a5
observed:
        .for 64
        .long $cccccccc
        .endfor
        .long $5a5a5a5a
results_end:
        .endsection
        .place code in ram
        .output "build/fp_math.hunk", format=hunk, sections=code
.endmodule
