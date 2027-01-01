.module main
; Distinguish source setup, register selection and shifting.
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
        DATASTM D9,#0,(A0)+
        DATASTM D17,#0,(A0)+
        DATASTM D20,#0,(A0)+
        VSTOREM V17,#0,(A0)
        LEA seeds,A0
        DATALDM (A0)+,D17,#0
        DATALDM (A0)+,D20,#0
        DATALDM (A0)+,D9,#0
        LEA results,A2
        MOVE.L #$23456788,D1
        MOVEX.L D1,D17
        MOVEQ #2,D0
        MOVEX.L D0,D20
        MOVEQ #16,D0
        MOVEX.L D0,D9
        DATASTM D17,#0,(A2)+
        DATASTM D20,#0,(A2)+
        DATASTM D9,#0,(A2)+
        MOVE.L D1,(A2)+
        ; Seed through the independently tested multiple transfer path.
        LEA independent,A0
        DATALDM (A0)+,D17,#0
        DATALDM (A0)+,D20,#0
        DATALDM (A0)+,D9,#0
        MOVEQ #6,D4
        DATASTM D17,#0,(A2)+
        DATASTM D20,#0,(A2)+
        DATASTM D9,#0,(A2)+
        MOVE.L D4,(A2)+
        MOVE.L #$12345678,D0
        MOVE.L #$40000000,D1
        MOVEC ACC0,D5
        MOVEC ACC1,D6
        MAAC D0,D1>>,ACC0
        MOVEC ACC0,D2
        MOVE.L D2,(A2)+
        MAAC D0,D17,ACC0
        MOVEC ACC0,D2
        MOVE.L D2,(A2)+
        MAAC D0,D17>>,ACC0
        MOVEC ACC0,D2
        MOVE.L D2,(A2)+
        MAAC D0,D17<<,ACC0
        MOVEC ACC0,D2
        MOVE.L D2,(A2)+
        ; MSAC reinstates the visible words only. The first reads lose hidden bits.
        MOVE.L #$80000000,D1
        MSAC D5,D1<<,ACC0
        MSAC D6,D1<<,ACC1
        ; Three distinct count decoys. Verify masked source by ordinary store.
        LEA source,A0
        VMOVE16C (A0),(A2)+,D20
        VMOVE16 (A0),V17
        VMOVE16 V17,(A2)+
        MOVE.L #$9001,D3
        STOREMASK V17,D3,(A2)+
        ; Compare word and long LEA plus indirect transfer with d16(An).
        LEA indexed,A1
        MOVEQ #4,D3
        LEA 0(A0,D3.W*4),A2
        VMOVE16 (A2),(A1)
        LEA indexed_long,A1
        LEA 0(A0,D3.L*4),A2
        VMOVE16 (A2),(A1)
        LEA displaced,A1
        VMOVE16 16(A0),(A1)
        LEA saved,A0
        DATALDM (A0)+,D9,#0
        DATALDM (A0)+,D17,#0
        DATALDM (A0)+,D20,#0
        VLOADM (A0),V17,#0
        .include "capture.i"
observed_msg:
        .byte "OBS bank_controls",10,0
        .align 4
saved:
        .long 0,0,0,0,0,0,0
seeds:
        .long $11223344,7,9
independent:
        .long $23456788,2,11
source:
        .long $11002200,$33445566,$778899aa,$bbccddee
        .long $9f8e7d6c,$5b4a3928,$1706f5e4,$d3c2b1a0
        .long $a0a1a2a3,$a4a5a6a7,$a8a9aaab,$acadaeaf
        .long $b0b1b2b3,$b4b5b6b7,$b8b9babb,$bcbdbebf
        .long $c0c1c2c3,$c4c5c6c7,$c8c9cacb,$cccdcecf
results:
        .long 0,0,0,0
        .long 0,0,0,0
        .long 0,0,0,0
        .long $cccccccc,$cccccccc,$cccccccc,$cccccccc
        .long 0,0,0,0
        .long $cccccccc,$cccccccc,$cccccccc,$cccccccc
indexed:
        .long 0,0,0,0
indexed_long:
        .long 0,0,0,0
displaced:
        .long 0,0,0,0
results_end:
        .endsection
        .place code in ram
        .output "build/bank_controls.hunk", format=hunk, sections=code
.endmodule
