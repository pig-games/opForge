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
        ; Vary all five putative Dh bits independently while keeping Dl
        ; and the source distinct from every selected register.
        LEA saved,A0
        DATASTM D0,#31,(A0)
        LEA results,A2
        MOVEQ #-1,D6
        MOVEQ #-1,D7
        MOVEQ #0,D0
        .word $4c06,$7400
        MOVE.L D0,(A2)+
        MOVE.L D7,(A2)+
        MOVEQ #-1,D7
        MOVEQ #0,D1
        .word $4c06,$7401
        MOVE.L D1,(A2)+
        MOVE.L D7,(A2)+
        MOVEQ #-1,D7
        MOVEQ #0,D2
        .word $4c06,$7402
        MOVE.L D2,(A2)+
        MOVE.L D7,(A2)+
        MOVEQ #-1,D7
        MOVEQ #0,D4
        .word $4c06,$7404
        MOVE.L D4,(A2)+
        MOVE.L D7,(A2)+
        LEA zero,A1
        DATALDM (A1),D8,#0
        DATALDM (A1),D16,#0
        DATALDM (A1),D26,#0
        DATALDM (A1),D31,#0
        MOVEQ #-1,D7
        MOVEQ #42,D0
        .word $4c06,$7408
        DATASTM D8,#0,(A2)+
        MOVE.L D7,(A2)+
        MOVEQ #-1,D7
        .word $4c06,$7410
        DATASTM D16,#0,(A2)+
        MOVE.L D7,(A2)+
        MOVEQ #-1,D7
        .word $4c06,$741a
        DATASTM D26,#0,(A2)+
        MOVE.L D7,(A2)+
        MOVE.L D0,(A2)+
        MOVE.L D2,(A2)+
        ; Three distinct banked fields. $80000003 * 3 = $0000000180000009.
        LEA seeds,A1
        DATALDM (A1)+,D17,#0
        DATALDM (A1),D19,#0
        MOVEQ #11,D1
        MOVEQ #13,D3
        .word $4c01,$369f
        DATASTM D31,#0,(A2)+
        DATASTM D19,#0,(A2)+
        MOVE.L D1,(A2)+
        MOVE.L D3,(A2)+
        LEA saved,A0
        DATALDM (A0),D0,#31
        .include "capture.i"
observed_msg:
        .byte "OBS mulu_controls",10,0
        .align 4
zero:
        .long 0
seeds:
        .long 3,$80000003
saved:
        .for 32
        .long 0
        .endfor
results:
        .for 20
        .long 0
        .endfor
results_end:
        .endsection
        .place code in ram
        .output "build/mulu_controls.hunk", format=hunk, sections=code
.endmodule
