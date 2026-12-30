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
        ; Fixed bounded X/Y, both bases writable, distinct D5/D21 strides.
        LEA (A10),A5
        .BoundUpperXY
        LEA saved,A0
        DATASTM D17,#0,(A0)+
        DATASTM D21,#0,(A0)
        LEA high_inputs,A0
        DATALDM (A0)+,D17,#0
        DATALDM (A0),D21,#0
        MOVEQ #6,D5
        MOVEQ #0,D3
        MOVEQ #0,D4
        LEA upper,A0
        LEA 0(A0),A10
        LEA lower,A2
        MOVEA.L #$00038000,A3
        MOVEA.L #$00024000,A4
        MOVEQ #$31,D1
        REX D1,(A2,A3,A4*D5)
        MOVEA.L #$00048000,A3
        MOVEQ #$32,D1
        .word $feb2,$513f,$4003  ; raw WIDTH field 21
        MOVEA.L #$00058000,A3
        MOVEQ #$33,D1
        REX D17,(A2,A3,A4*D5)
        MOVEA.L #$00068000,A3
        MOVEQ #$34,D1
        REX D1,(A10,A3,A4*D5)
        LEA 0(A5),A10
        .RestoreUpperXY
        LEA saved,A0
        DATALDM (A0)+,D17,#0
        DATALDM (A0),D21,#0
        .include "capture.i"
observed_msg:
        .byte "OBS rex_controls",10,0
        .align 4
saved:
        .long 0,0
high_inputs:
        .long $57,7
results:
        .long $a5a5a5a5
lower:
        .for 32
        .long $cccccccc
        .endfor
        .long $5a5a5a5a
        .long $a5a5a5a5
upper:
        .for 32
        .long $dddddddd
        .endfor
        .long $5a5a5a5a
results_end:
        .endsection
        .place code in ram
        .output "build/rex_controls.hunk", format=hunk, sections=code
.endmodule
