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
        ; Save and seed the upper address file through scalar LEA.
        LEA saved,A6
        LEA (A8),A0
        MOVE.L A0,(A6)+
        LEA (A9),A0
        MOVE.L A0,(A6)+
        LEA (A10),A0
        MOVE.L A0,(A6)+
        LEA (A11),A0
        MOVE.L A0,(A6)+
        LEA (A12),A0
        MOVE.L A0,(A6)+
        LEA (A13),A0
        MOVE.L A0,(A6)+
        LEA (A14),A0
        MOVE.L A0,(A6)+
        LEA (A15),A0
        MOVE.L A0,(A6)+
        MOVEA.L #$100,A0
        LEA 8(A0),A8
        LEA 9(A0),A9
        LEA 10(A0),A10
        LEA 11(A0),A11
        LEA 12(A0),A12
        LEA 13(A0),A13
        LEA 14(A0),A14
        LEA 15(A0),A15
        MOVEA.L #$200,A0
        MOVEA.L #$201,A1
        MOVEA.L #$202,A2
        MOVEA.L #$203,A3
        MOVEA.L #$204,A4
        MOVEA.L #$205,A5
        ; AMMX row 10. Only read A7. Never load a register list here.
        LEA results,A6
        MOVE.L SP,(A6)+
        LEA upper,A6
        ; Start A8, repeat 7. Then A14, repeat 3 across A15/A0.
        .word $fe1e,$8780
        MOVE.L A6,D0
        LEA wrapped,A6
        .word $fe1e,$e380
        MOVE.L A6,D1
        ; Counts 15, 16, 31. Reserve 32 longs per destination.
        LEA all_regs,A6
        MOVE.L A6,D2
        .word $fe1e,$0f80
        MOVE.L A6,D3
        LEA extra,A6
        MOVE.L A6,D4
        .word $fe5e,$0080
        MOVE.L A6,D5
        LEA twice,A6
        MOVE.L A6,D6
        .word $fe5e,$0f80
        MOVE.L A6,D7
        LEA upper,A6
        MOVEA.L D0,A0
        SUBA.L A6,A0
        MOVE.L A0,D0
        LEA wrapped,A6
        MOVEA.L D1,A0
        SUBA.L A6,A0
        MOVE.L A0,D1
        SUB.L D2,D3
        SUB.L D4,D5
        SUB.L D6,D7
        LEA pointers_end,A6
        MOVEM.L D0-D7,-(A6)
        LEA saved,A6
        MOVEA.L (A6)+,A0
        LEA 0(A0),A8
        MOVEA.L (A6)+,A0
        LEA 0(A0),A9
        MOVEA.L (A6)+,A0
        LEA 0(A0),A10
        MOVEA.L (A6)+,A0
        LEA 0(A0),A11
        MOVEA.L (A6)+,A0
        LEA 0(A0),A12
        MOVEA.L (A6)+,A0
        LEA 0(A0),A13
        MOVEA.L (A6)+,A0
        LEA 0(A0),A14
        MOVEA.L (A6)+,A0
        LEA 0(A0),A15
        .include "capture.i"
observed_msg:
        .byte "OBS raw_addr_repeat",10,0
        .align 4
saved:
        .for 8
        .long 0
        .endfor
results:
        .long 0
        .long $a5a5a5a5
upper:
        .for 32
        .long $cccccccc
        .endfor
        .long $5a5a5a5a
        .long $a5a5a5a5
wrapped:
        .for 32
        .long $cccccccc
        .endfor
        .long $5a5a5a5a
        .long $a5a5a5a5
all_regs:
        .for 32
        .long $cccccccc
        .endfor
        .long $5a5a5a5a
        .long $a5a5a5a5
extra:
        .for 32
        .long $cccccccc
        .endfor
        .long $5a5a5a5a
        .long $a5a5a5a5
twice:
        .for 32
        .long $cccccccc
        .endfor
        .long $5a5a5a5a
        .for 8
        .long 0
        .endfor
pointers_end:
results_end:
        .endsection
        .place code in ram
        .output "build/raw_addr_repeat.hunk", format=hunk, sections=code
.endmodule
