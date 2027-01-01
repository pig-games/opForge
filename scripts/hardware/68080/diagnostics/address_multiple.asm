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
        ; AMMX ADDRSTM/ADDRLDM rows, bit 7 set, repeat 1. No SP overlap.
        LEA (A10),A4
        LEA (A11),A5
        LEA saved,A0
        DATASTM D10,#1,(A0)
        MOVEA.L #$11223344,A2
        MOVEA.L #$22334455,A3
        MOVEA.L #$33445566,A0
        LEA 0(A0),A10
        MOVEA.L #$44556677,A0
        LEA 0(A0),A11
        MOVEQ #42,D2
        MOVEQ #43,D3
        LEA decoys,A0
        DATALDM (A0),D10,#1
        LEA low_store,A0
        .word $fe18,$2180
        LEA high_store,A1
        .word $fe19,$a180
        LEA deltas,A6
        LEA low_store,A2
        SUBA.L A2,A0
        MOVE.L A0,(A6)+
        LEA high_store,A2
        SUBA.L A2,A1
        MOVE.L A1,(A6)+
        LEA inputs,A0
        .word $fe18,$2182
        MOVE.L A2,(A6)+
        MOVE.L A3,(A6)+
        MOVE.L D2,(A6)+
        MOVE.L D3,(A6)+
        LEA inputs,A1
        SUBA.L A1,A0
        MOVE.L A0,(A6)+
        LEA inputs_high,A0
        .word $fe18,$a182
        LEA (A10),A1
        MOVE.L A1,(A6)+
        LEA (A11),A1
        MOVE.L A1,(A6)+
        DATASTM D10,#1,(A6)+
        LEA inputs_high,A1
        SUBA.L A1,A0
        MOVE.L A0,(A6)+
        LEA 0(A4),A10
        LEA 0(A5),A11
        LEA saved,A0
        DATALDM (A0),D10,#1
        .include "capture.i"
observed_msg:
        .byte "OBS address_multiple",10,0
        .align 4
saved:
        .long 0,0
decoys:
        .long 51,52
inputs:
        .long $55667788,$66778899
inputs_high:
        .long $778899aa,$8899aabb
results:
        .long $a5a5a5a5
low_store:
        .long 0,0,$5a5a5a5a
        .long $a5a5a5a5
high_store:
        .long 0,0,$5a5a5a5a
deltas:
        .for 12
        .long 0
        .endfor
results_end:
        .endsection
        .place code in ram
        .output "build/address_multiple.hunk", format=hunk, sections=code
.endmodule
