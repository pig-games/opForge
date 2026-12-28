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
        VSTOREM V1,#1,(A0)
        LEA mask,A0
        VLOADM (A0),V1,#0
        LEA observed,A1
        MOVEQ #1,D1
        ; All five reads should begin at target. The index adds four.
        VAND base_data.L(PC,D1.L*4),V1,V2
        VSTOREM V2,#0,(A1)+
        VLOADM base_data.W(PC,D1.W*4),V2,#0
        VSTOREM V2,#0,(A1)+
        SPLATL target(PC),V2
        VSTOREM V2,#0,(A1)+
        DATALDM base_data(PC,D1.W*4),D2,#0
        MOVE.L D2,(A1)+
        ADDRLDM target(PC),A2,#0
        MOVE.L A2,(A1)+
        BRA done
base_data:
        .long $f0f1f2f3
target:
        .long $01020304,$05060708,$090a0b0c,$0d0e0f10
        .long $11121314
done:
        LEA saved,A0
        VLOADM (A0),V1,#1
        .include "capture.i"
observed_msg:
        .byte "OBS vector_pc_forward",10,0
        .align 4
mask:
        .long -1,-1,-1,-1
saved:
        .for 8
        .long 0
        .endfor
results:
        .long $a5a5a5a5
observed:
        .for 14
        .long $cccccccc
        .endfor
        .long $5a5a5a5a
results_end:
        .endsection
        .place code in ram
        .output "build/vector_pc_forward.hunk", format=hunk, sections=code
.endmodule
