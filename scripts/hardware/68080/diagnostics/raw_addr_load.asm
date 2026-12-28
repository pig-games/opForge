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
        ; Scalar snapshots keep the readout independent of ADDRSTM.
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
        LEA begin_data,A6
        ; Keep the A15 input equal to SP even if the core aliases it.
        MOVE.L SP,28(A6)
        MOVE.L SP,36(A6)
        LEA observed,A5
        MOVE.L SP,(A5)+
        MOVEA.L #$200,A0
        MOVEA.L #$201,A1
        LEA 12(A0),A15
        ; A8-A15, then A14-A15/A0-A1.
        LEA begin_data,A6
        MOVE.L A6,D0
        .word $fe1e,$8782
        MOVE.L A6,D1
        SUB.L D0,D1
        MOVE.L D1,(A5)+
        MOVE.L A0,(A5)+
        MOVE.L A1,(A5)+
        LEA (A8),A0
        MOVE.L A0,(A5)+
        LEA (A9),A0
        MOVE.L A0,(A5)+
        LEA (A10),A0
        MOVE.L A0,(A5)+
        LEA (A11),A0
        MOVE.L A0,(A5)+
        LEA (A12),A0
        MOVE.L A0,(A5)+
        LEA (A13),A0
        MOVE.L A0,(A5)+
        LEA (A14),A0
        MOVE.L A0,(A5)+
        LEA (A15),A0
        MOVE.L A0,(A5)+
        LEA wrap_data,A6
        MOVE.L A6,D0
        .word $fe1e,$e382
        MOVE.L A6,D1
        SUB.L D0,D1
        MOVE.L D1,(A5)+
        MOVE.L A0,(A5)+
        MOVE.L A1,(A5)+
        LEA (A8),A0
        MOVE.L A0,(A5)+
        LEA (A9),A0
        MOVE.L A0,(A5)+
        LEA (A10),A0
        MOVE.L A0,(A5)+
        LEA (A11),A0
        MOVE.L A0,(A5)+
        LEA (A12),A0
        MOVE.L A0,(A5)+
        LEA (A13),A0
        MOVE.L A0,(A5)+
        LEA (A14),A0
        MOVE.L A0,(A5)+
        LEA (A15),A0
        MOVE.L A0,(A5)+
        ; Same EA field with bit 8 clear and set, distinct safe inputs.
        LEA low_data,A2
        LEA high_data,A0
        LEA 0(A0),A10
        MOVE.L A2,D0
        MOVE.L A0,D1
        MOVEA.L #$cccccccc,A3
        .word $fe1a,$3082
        MOVE.L A3,(A5)+
        MOVE.L A2,D2
        SUB.L D0,D2
        MOVE.L D2,(A5)+
        LEA (A10),A0
        MOVE.L A0,D2
        SUB.L D1,D2
        MOVE.L D2,(A5)+
        LEA low_data,A2
        LEA high_data,A0
        LEA 0(A0),A10
        MOVE.L A2,D0
        MOVE.L A0,D1
        MOVEA.L #$cccccccc,A3
        .word $ff1a,$3082
        MOVE.L A3,(A5)+
        MOVE.L A2,D2
        SUB.L D0,D2
        MOVE.L D2,(A5)+
        LEA (A10),A0
        MOVE.L A0,D2
        SUB.L D1,D2
        MOVE.L D2,(A5)+
        LEA low_data,A2
        LEA high_data,A0
        LEA 0(A0),A10
        MOVE.L A2,D0
        MOVE.L A0,D1
        MOVEA.L #$cccccccc,A3
        .word $ff12,$3082
        MOVE.L A3,(A5)+
        MOVE.L A2,D2
        SUB.L D0,D2
        MOVE.L D2,(A5)+
        LEA (A10),A0
        MOVE.L A0,D2
        SUB.L D1,D2
        MOVE.L D2,(A5)+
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
        .byte "OBS raw_addr_load",10,0
        .align 4
saved:
        .for 8
        .long 0
        .endfor
begin_data:
        .long $108,$109,$10a,$10b,$10c,$10d,$10e,0
wrap_data:
        .long $30e,0,$300,$301
low_data:
        .long $4444,$4445
high_data:
        .long $5555,$5556
results:
        .long $a5a5a5a5
observed:
        .for 32
        .long $cccccccc
        .endfor
        .long $5a5a5a5a
results_end:
        .endsection
        .place code in ram
        .output "build/raw_addr_load.hunk", format=hunk, sections=code
.endmodule
