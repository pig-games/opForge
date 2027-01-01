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
        ; INT Line 1, all eight immediate fields with postincrement.
        ; Preserve A8-A15 in case the core implements an earlier decode.
        LEA saved,A1
        LEA (A8),A2
        MOVE.L A2,(A1)+
        LEA (A9),A2
        MOVE.L A2,(A1)+
        LEA (A10),A2
        MOVE.L A2,(A1)+
        LEA (A11),A2
        MOVE.L A2,(A1)+
        LEA (A12),A2
        MOVE.L A2,(A1)+
        LEA (A13),A2
        MOVE.L A2,(A1)+
        LEA (A14),A2
        MOVE.L A2,(A1)+
        LEA (A15),A2
        MOVE.L A2,(A1)+
        LEA payload,A0
        .word $1058,$1258,$1458,$1658,$1858,$1a58,$1c58,$1e58
        LEA payload,A1
        SUBA.L A1,A0
        LEA results,A1
        MOVE.L A0,(A1)
        LEA saved,A1
        MOVEA.L (A1)+,A2
        LEA 0(A2),A8
        MOVEA.L (A1)+,A2
        LEA 0(A2),A9
        MOVEA.L (A1)+,A2
        LEA 0(A2),A10
        MOVEA.L (A1)+,A2
        LEA 0(A2),A11
        MOVEA.L (A1)+,A2
        LEA 0(A2),A12
        MOVEA.L (A1)+,A2
        LEA 0(A2),A13
        MOVEA.L (A1)+,A2
        LEA 0(A2),A14
        MOVEA.L (A1)+,A2
        LEA 0(A2),A15
        .include "capture.i"
observed_msg:
        .byte "OBS move3q_controls",10,0
        .align 4
saved:
        .long 0,0,0,0,0,0,0,0
results:
        .long 0,$a5a5a5a5
payload:
        .for 16
        .long $cccccccc
        .endfor
        .long $5a5a5a5a
results_end:
        .endsection
        .place code in ram
        .output "build/move3q_controls.hunk", format=hunk, sections=code
.endmodule
