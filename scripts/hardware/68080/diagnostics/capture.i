        ; Capture raw diagnostic data. No CPU pass/fail assertion is made.
        LEA dos_name,A1
        MOVEQ #36,D0
        MOVEA.L SysBase.W,A6
        JSR OpenLibrary(A6)
        TST.L D0
        BEQ no_dos
        MOVEA.L D0,A6
        LEA output_name,A0
        MOVE.L A0,D1
        MOVE.L #1006,D2
        JSR -30(A6)
        TST.L D0
        BEQ capture_failed
        MOVE.L D0,D4
        MOVE.L D4,D1
        LEA results,A0
        MOVE.L A0,D2
        MOVE.L #results_end-results,D3
        JSR -48(A6)
        MOVEQ #0,D5
        CMPI.L #results_end-results,D0
        BEQ close_file
        MOVEQ #20,D5
close_file:
        MOVE.L D4,D1
        JSR -36(A6)
        TST.L D0
        BNE check_write
        MOVEQ #20,D5
check_write:
        TST.L D5
        BNE capture_failed
        LEA observed_msg,A0
        MOVE.L A0,D1
        JSR PutStr(A6)
        MOVEQ #0,D5
        BRA close_dos
capture_failed:
        MOVEQ #20,D5
close_dos:
        MOVEA.L A6,A1
        MOVEA.L SysBase.W,A6
        JSR CloseLibrary(A6)
        BRA exit
no_dos:
        MOVEQ #20,D5
exit:
        MOVE.L D5,D0
        MOVEM.L (SP)+,D2-D7/A2-A6
        RTS
dos_name:
        .byte "dos.library",0
output_name:
        .byte "output.bin",0
