.module main
; Independent indexed address, equality and ordering controls for the BANK prefix.
        .cpu 68080
        .region ram, $0000, $ffff
        .section code, kind=code
SysBase = 4
OpenLibrary = -552
CloseLibrary = -414
PutStr = -948
start:
        MOVEM.L D2-D4/A2-A6,-(SP)
        LEA (A15),A3
        LEA saved,A0
        DATASTM D24,#0,(A0)
        ; A4 + 16 + 3*4 = $101c. No dereference of the computed pointer.
        MOVEA.L #$1000,A4
        MOVEQ #3,D2
        LEA 16(A4,D2.L*4),A15
        LEA (A15),A1
        CMPA.L #$101c,A1
        BNE failed
        LEA seed,A0
        DATALDM (A0)+,D24,#0
        MOVEQ #0,D0
        CMP.L A15,D24
        BNE failed
        ; D0 would compare equal if the prefix selected the wrong bank.
        DATALDM (A0)+,D24,#0
        MOVE.L #$101c,D0
        CMP.L A15,D24
        BCC failed
        DATALDM (A0),D24,#0
        CMP.L A15,D24
        BLS failed
        CMPI.L #$101c,D0
        BNE failed
        MOVEQ #0,D2
        LEA pass_msg,A2
        BRA report
failed:
        MOVEQ #10,D2
        LEA fail_msg,A2
report:
        LEA 0(A3),A15
        LEA saved,A0
        DATALDM (A0),D24,#0
        LEA dos_name,A1
        MOVEQ #36,D0
        MOVEA.L SysBase.W,A6
        JSR OpenLibrary(A6)
        TST.L D0
        BEQ no_dos
        MOVEA.L D0,A6
        MOVE.L A2,D1
        JSR PutStr(A6)
        TST.L D2
        BNE close_dos
        LEA output_name,A0
        MOVE.L A0,D1
        MOVE.L #1006,D2
        JSR -30(A6)
        MOVEQ #20,D2
        TST.L D0
        BEQ close_dos
        MOVE.L D0,D4
        MOVE.L D4,D1
        LEA pass_msg,A0
        MOVE.L A0,D2
        MOVEQ #pass_end-pass_msg,D3
        JSR -48(A6)
        MOVE.L D0,D3
        MOVE.L D4,D1
        JSR -36(A6)
        MOVEQ #20,D2
        TST.L D0
        BEQ close_dos
        CMPI.L #pass_end-pass_msg,D3
        BNE close_dos
        MOVEQ #0,D2
close_dos:
        MOVEA.L A6,A1
        MOVEA.L SysBase.W,A6
        JSR CloseLibrary(A6)
        BRA exit
no_dos:
        MOVEQ #20,D2
exit:
        MOVE.L D2,D0
        MOVEM.L (SP)+,D2-D4/A2-A6
        RTS
dos_name:
        .byte "dos.library",0
output_name:
        .byte "output.bin",0
pass_msg:
        .byte "PASS indexed_upper_compare",10
pass_end:
        .byte 0
fail_msg:
        .byte "FAIL indexed_upper_compare",10,0
        .align 4
saved:
        .long 0
seed:
        .long $101c,$101b,$101d
        .endsection
        .place code in ram
        .output "build/indexed_upper_compare.hunk", format=hunk, sections=code
.endmodule
