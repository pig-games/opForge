.module main
; INT 101. One guarded target for each immediate and writable EA.
        .cpu 68080
        .region ram, $0000, $ffff
        .section code, kind=code
SysBase = 4
OpenLibrary = -552
CloseLibrary = -414
PutStr = -948
start:
        MOVEM.L D2-D7/A2-A6,-(SP)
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
        LEA observed,A1
; The 96-byte data area is at row+4. A0 and A4 start at +52 and +36.
; Each EA gets all eight fields. Record both deltas, CCR and D2.
Prime .macro
        LEA 52(A1),A0
        LEA 36(A1),A4
        MOVEA.L A0,A5
        MOVEA.L A4,A6
        MOVEQ #4,D2
        MOVEQ #2,D3
        MOVEA.L D3,A2
        MOVEQ #21,D6
        MOVE D6,CCR
.endmacro
Record .macro
        MOVE CCR,D1
        ANDI.L #$1f,D1
        SUBA.L A5,A0
        SUBA.L A6,A4
        LEA 104(A1),A3
        MOVE.L A0,(A3)+
        MOVE.L A4,(A3)+
        MOVE.L D1,(A3)+
        MOVE.L D2,(A3)
        LEA 120(A1),A1
.endmacro
Simple .macro opcode
        .for field in 0..=7
        .Prime
        .word .opcode+field*$200
        .Record
        .endfor
.endmacro
Extended .macro opcode,extension
        .for field in 0..=7
        .Prime
        .word .opcode+field*$200,.extension
        .Record
        .endfor
.endmacro
        .Simple $1050 ; (A0)
        .Simple $1058 ; (A0)+
        .Simple $1060 ; -(A0)
        .Simple $105c ; (A4)+
        .Extended $1068,$000c ; 12(A0)
        .Extended $1068,$fff4 ; -12(A0)
        .Extended $1070,$2008 ; 8(A0,D2.W)
        .Extended $1070,$2a04 ; 4(A0,D2.L*2)
        .Extended $1070,$2cfc ; -4(A0,D2.L*4)
        .Extended $1070,$2eec ; -20(A0,D2.L*8)
        .Extended $1070,$aa08 ; 8(A0,A2.L*2)

        ; Absolute long. The loader must relocate every target into
        ; its own row. Never substitute an absolute short address.
        .for field in 0..=7
        .Prime
        .word $1079+field*$200
        .long observed+(88+field)*120+64
        .Record
        .endfor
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
        .byte "OBS raw_m3mem",10,0
        .align 4
saved:
        .long 0,0,0,0,0,0,0,0
results:
        .long $a5a5a5a5
observed:
        .for 96
        .long $a5a5a5a5
        .for 24
        .long $cccccccc
        .endfor
        .long $5a5a5a5a,$cccccccc,$cccccccc,$cccccccc,$cccccccc
        .endfor
        .long $5a5a5a5a
results_end:
        .endsection
        .place code in ram
        .output "build/raw_m3mem.hunk", format=hunk, sections=code
.endmodule
