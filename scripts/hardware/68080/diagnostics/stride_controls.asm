.module main
; Core 13020 diagnostic. Return observations without asserting a CPU pass.
; Reserved WIDTH bits are literal diagnostic controls only. Do not run
; these on a new core without first confirming their behavior and safety.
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
        .SeedD1Aliases
        DATASTM D13,#0,(A0)+
        DATASTM D21,#0,(A0)+
        DATASTM D29,#0,(A0)+
        LEA seeds,A0
        DATALDM (A0)+,D13,#0
        DATALDM (A0)+,D21,#0
        DATALDM (A0)+,D29,#0
        LEA results,A1
        DATASTM D13,#0,(A1)+
        DATASTM D21,#0,(A1)+
        DATASTM D29,#0,(A1)+
        MOVEQ #16,D2
        MOVEQ #6,D5
        MOVE.L D5,(A1)+
        LEA upper,A0
        LEA 0(A0),A10
        LEA lower,A2
        MOVE.L #$00050000,D3
        MOVE.L #$00030000,D4
        MOVEA.L #$00038000,A3
        MOVEA.L #$00024000,A4
        ; D2 and D5 differ. Neither aliases D1 or the coordinate decoys.
        MOVEQ #0,D1
        TEX (A2,A3,A4*D2),D1
        MOVE.L D1,(A1)+
        TEX (A2,A3,A4*D5),D1
        MOVE.L D1,(A1)+
        .word $fe32,$d13e,$4003  ; raw WIDTH field 13
        MOVE.L D1,(A1)+
        .word $feb2,$513e,$4003  ; raw WIDTH field 21
        MOVE.L D1,(A1)+
        .word $feb2,$d13e,$4003  ; raw WIDTH field 29
        MOVE.L D1,(A1)+
        TEX (A10,A3,A4*D5),D1
        MOVE.L D1,(A1)+
        .word $ffb2,$513e,$4003  ; raw WIDTH field 21
        MOVE.L D1,(A1)+
        MOVEQ #4,D5
        .word $feb2,$513e,$4003  ; raw WIDTH field 21
        MOVE.L D1,(A1)+
        MOVEA.L #$00010000,A4
        TEX (A2,A3,A4*D5),D1
        MOVE.L D1,(A1)+
        MOVEA.L #$00020000,A3
        TEX (A2,A3,A4*D5),D1
        MOVE.L D1,(A1)+
        MOVEA.L #0,A4
        TEX (A2,A3,A4*D5),D1
        MOVE.L D1,(A1)+
        TEX (A10,A3,A4*D5),D1
        MOVE.L D1,(A1)+
        LEA 0(A5),A10
        .RestoreUpperXY
        LEA saved,A0
        .LoadD1Aliases A0
        DATALDM (A0)+,D13,#0
        DATALDM (A0)+,D21,#0
        DATALDM (A0)+,D29,#0
        .include "capture.i"
observed_msg:
        .byte "OBS stride_controls",10,0
        .align 4
d1_aliases:
        .long $192a3b4c,$40516273,$748596a7
saved:
        .long 0,0,0
        .long 0,0,0
seeds:
        .long 13,7,9
lower:
        .for i in 0..=127
        .byte i
        .endfor
upper:
        .for i in 128..=255
        .byte i
        .endfor
results:
        .long 0,0,0,0,0,0,0,0
        .long 0,0,0,0,0,0,0,0
results_end:
        .endsection
        .place code in ram
        .output "build/stride_controls.hunk", format=hunk, sections=code
.endmodule
