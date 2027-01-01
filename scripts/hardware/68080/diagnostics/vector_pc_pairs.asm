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
        LEA target,A0
        MOVEQ #1,D1
        VAND (A0),V1,V2
        VSTOREM V2,#0,(A1)+
        BRA reads
        .long $fffefdfc
base_data:
        .long $f0f1f2f3
target:
        .long $01020304,$05060708,$090a0b0c,$0d0e0f10
        .long $11121314,$15161718
reads:
        ; AMMX row 25. Raw d16, brief, full word and full long.
        .word $fe3a,$1208,$ffe4
        VSTOREM V2,#0,(A1)+
        .word $fe3b,$1208,$14d6
        VSTOREM V2,#0,(A1)+
        .word $fe3b,$1208,$1520,$ffcc
        VSTOREM V2,#0,(A1)+
        .word $fe3b,$1208,$1d30,$ffff,$ffc0
        VSTOREM V2,#0,(A1)+
        ; Matching symbolic operands with a nonzero runtime index.
        VAND target(PC),V1,V2
        VSTOREM V2,#0,(A1)+
        VAND base_data(PC,D1.W*4),V1,V2
        VSTOREM V2,#0,(A1)+
        VAND base_data.W(PC,D1.W*4),V1,V2
        VSTOREM V2,#0,(A1)+
        VAND base_data.L(PC,D1.L*4),V1,V2
        VSTOREM V2,#0,(A1)+
        LEA saved,A0
        VLOADM (A0),V1,#1
        .include "capture.i"
observed_msg:
        .byte "OBS vector_pc_pairs",10,0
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
        .for 36
        .long $cccccccc
        .endfor
        .long $5a5a5a5a
results_end:
        .endsection
        .place code in ram
        .output "build/vector_pc_pairs.hunk", format=hunk, sections=code
.endmodule
