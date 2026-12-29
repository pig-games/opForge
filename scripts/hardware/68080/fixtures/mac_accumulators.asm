.module main
; Standalone AmigaOS behavioral probe. Expected memory values are independent fixed bit patterns.
        .cpu 68080
        .fpu 68080
        .region ram, $0000, $ffff
        .section code, kind=code
SysBase = 4
OpenLibrary = -552
CloseLibrary = -414
PutStr = -948
start:
        MOVEM.L D2-D6/A2/A6,-(SP)
        LEA saved_multiplier,A0
        DATASTM D17,#0,(A0)
        MOVEC ACC0,D5
        MOVEC ACC1,D6
        ; Exact positive product, no low-bit rounding. Compare separately
        ; encoded single/dual aliases and mixed-target results, not an assumed
        ; bit slice of the 48-bit accumulator returned through MOVEC.
        MOVE.L #$40000000,D0
        MOVE.L #$40000000,D1
        MAAC D0,D1,ACC0
        MOVEC ACC0,D3
        TST.L D3
        BEQ failed
        MOVEC ACC0,D2
        TST.L D2
        BNE failed
        MAAAC D0,D1,ACC0,ACC0
        MOVEC ACC0,D2
        CMP.L D3,D2
        BNE failed
        MSAC D0,D1,ACC0
        MOVEC ACC0,D4
        TST.L D4
        BEQ failed
        MSSAC D0,D1,ACC0,ACC0
        MOVEC ACC0,D2
        CMP.L D4,D2
        BNE failed
        MOVEC ACC0,D2
        MOVEC ACC1,D2
        MASAC D0,D1,ACC0,ACC1
        MOVEC ACC0,D2
        CMP.L D3,D2
        BNE failed
        MOVEC ACC1,D2
        CMP.L D4,D2
        BNE failed
        MOVEC ACC1,D2
        TST.L D2
        BNE failed
        ; The same product from a halved or doubled multiplier provides a
        ; reference independent of the accumulator's MOVEC result slice.
        MOVE.L #$20000000,D1
        MAAC D0,D1<<,ACC0
        MOVEC ACC0,D2
        CMP.L D3,D2
        BNE failed
        MAAC D0,D1,ACC0
        MOVEC ACC0,D4
        TST.L D4
        BEQ failed
        ; MOVEX.L reverses bytes. Seed D17 independently of D1.
        LEA multiplier,A0
        DATALDM (A0),D17,#0
        MAAC D0,D17>>,ACC0
        MOVEC ACC0,D2
        CMP.L D4,D2
        BNE failed
        MOVEQ #0,D2
        LEA pass_msg,A2
        BRA report
failed:
        MOVEQ #10,D2
        LEA fail_msg,A2
report:
        MOVEC ACC0,D0
        MOVEC ACC1,D0
        ; MSAC reinstates the visible words only. The first reads lose hidden bits.
        MOVE.L #$80000000,D1
        MSAC D5,D1<<,ACC0
        MSAC D6,D1<<,ACC1
        LEA saved_multiplier,A0
        DATALDM (A0),D17,#0
        LEA dos_name,A1
        MOVEQ #36,D0
        MOVEA.L SysBase.W,A6
        JSR OpenLibrary(A6)
        TST.L D0
        BEQ no_dos
        MOVEA.L D0,A6
        MOVE.L A2,D1
        JSR PutStr(A6)
        MOVEA.L A6,A1
        MOVEA.L SysBase.W,A6
        JSR CloseLibrary(A6)
        BRA exit
no_dos:
        MOVEQ #20,D2
exit:
        MOVE.L D2,D0
        MOVEM.L (SP)+,D2-D6/A2/A6
        RTS
        .align 4
saved_multiplier:
        .long 0
multiplier:
        .long $40000000
dos_name:
        .byte "dos.library",0
pass_msg:
        .byte "PASS mac_accumulators",10,0
fail_msg:
        .byte "FAIL mac_accumulators",10,0
        .endsection
        .place code in ram
        .output "build/mac_accumulators.hunk", format=hunk, sections=code
.endmodule
