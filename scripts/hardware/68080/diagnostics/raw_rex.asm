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
        .include "texture_limits.i"
start:
        MOVEM.L D2-D7/A2-A6,-(SP)
        LEA (A10),A5
        .BoundUpperXY
        LEA saved,A0
        DATASTM D17,#0,(A0)+
        DATASTM D21,#0,(A0)
        LEA seeds,A0
        DATALDM (A0)+,D17,#0
        DATALDM (A0),D21,#0
        MOVEQ #6,D5
        MOVEQ #$31,D1
        MOVEQ #0,D3
        MOVEQ #0,D4
        LEA upper,A0
        LEA 0(A0),A10
        LEA lower,A2
        MOVEA.L #$00038000,A3
        MOVEA.L #$00024000,A4
        LEA results,A1
        MOVE.L D1,(A1)+
        DATASTM D17,#0,(A1)+
        MOVE.L D5,(A1)+
        DATASTM D21,#0,(A1)+
        ; AMMX 69/70 with confirmed mode 110 and W3 bit 15/3.
        .word $fe32,$513f,$c00b
        MOVEA.L #$00048000,A3
        MOVEQ #$32,D1
        .word $feb2,$513f,$c00b
        MOVEA.L #$00058000,A3
        MOVEQ #$33,D1
        .word $fe72,$513f,$c00b
        MOVEA.L #$00068000,A3
        MOVEQ #$34,D1
        .word $ff32,$513f,$c00b
        LEA 0(A5),A10
        .RestoreUpperXY
        LEA saved,A0
        DATALDM (A0)+,D17,#0
        DATALDM (A0),D21,#0
        .include "capture.i"
observed_msg:
        .byte "OBS raw_rex",10,0
        .align 4
saved:
        .long 0,0
seeds:
        .long $57,11
results:
        .long 0,0,0,0
        .long $a5a5a5a5
lower:
        .for 32
        .long $cccccccc
        .endfor
        .long $5a5a5a5a,$a5a5a5a5
upper:
        .for 32
        .long $dddddddd
        .endfor
        .long $5a5a5a5a
results_end:
        .endsection
        .place code in ram
        .output "build/raw_rex.hunk", format=hunk, sections=code
.endmodule
