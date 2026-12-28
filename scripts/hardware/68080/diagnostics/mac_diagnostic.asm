.module main
; Diagnostic: independent MAC operations and read-clear behavior.
; Record returned accumulator words without assuming a particular slice.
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
        DATASTM D17,#0,(A0)+
        MOVEC ACC0,D2
        MOVE.L D2,(A0)+
        MOVEC ACC1,D2
        MOVE.L D2,(A0)+
        ; original_product
        MOVEQ #0,D2
        MOVEC D2,ACC0
        MOVEC D2,ACC1
        MOVE.L #$40000000,D0
        MOVE.L #$40000000,D1
        MAAC D0,D1,ACC0
        LEA result_original_product,A0
        MOVEC ACC0,D2
        MOVE.L D2,(A0)+
        MOVEC ACC0,D2
        MOVE.L D2,(A0)+
        MOVEC ACC1,D2
        MOVE.L D2,(A0)+
        MOVEC ACC1,D2
        MOVE.L D2,(A0)+
        ; mixed_product
        MOVEQ #0,D2
        MOVEC D2,ACC0
        MOVEC D2,ACC1
        MOVE.L #$12345678,D0
        MOVE.L #$23456788,D1
        MAAC D0,D1,ACC0
        LEA result_mixed_product,A0
        MOVEC ACC0,D2
        MOVE.L D2,(A0)+
        MOVEC ACC0,D2
        MOVE.L D2,(A0)+
        MOVEC ACC1,D2
        MOVE.L D2,(A0)+
        MOVEC ACC1,D2
        MOVE.L D2,(A0)+
        ; add_same
        MOVEQ #0,D2
        MOVEC D2,ACC0
        MOVEC D2,ACC1
        MOVE.L #$12345678,D0
        MOVE.L #$23456788,D1
        MAAAC D0,D1,ACC0,ACC0
        LEA result_add_same,A0
        MOVEC ACC0,D2
        MOVE.L D2,(A0)+
        MOVEC ACC0,D2
        MOVE.L D2,(A0)+
        MOVEC ACC1,D2
        MOVE.L D2,(A0)+
        MOVEC ACC1,D2
        MOVE.L D2,(A0)+
        ; subtract
        MOVEQ #0,D2
        MOVEC D2,ACC0
        MOVEC D2,ACC1
        MOVE.L #$12345678,D0
        MOVE.L #$23456788,D1
        MSAC D0,D1,ACC0
        LEA result_subtract,A0
        MOVEC ACC0,D2
        MOVE.L D2,(A0)+
        MOVEC ACC0,D2
        MOVE.L D2,(A0)+
        MOVEC ACC1,D2
        MOVE.L D2,(A0)+
        MOVEC ACC1,D2
        MOVE.L D2,(A0)+
        ; subtract_same
        MOVEQ #0,D2
        MOVEC D2,ACC0
        MOVEC D2,ACC1
        MOVE.L #$12345678,D0
        MOVE.L #$23456788,D1
        MSSAC D0,D1,ACC0,ACC0
        LEA result_subtract_same,A0
        MOVEC ACC0,D2
        MOVE.L D2,(A0)+
        MOVEC ACC0,D2
        MOVE.L D2,(A0)+
        MOVEC ACC1,D2
        MOVE.L D2,(A0)+
        MOVEC ACC1,D2
        MOVE.L D2,(A0)+
        ; mixed_targets
        MOVEQ #0,D2
        MOVEC D2,ACC0
        MOVEC D2,ACC1
        MOVE.L #$12345678,D0
        MOVE.L #$23456788,D1
        MASAC D0,D1,ACC0,ACC1
        LEA result_mixed_targets,A0
        MOVEC ACC0,D2
        MOVE.L D2,(A0)+
        MOVEC ACC0,D2
        MOVE.L D2,(A0)+
        MOVEC ACC1,D2
        MOVE.L D2,(A0)+
        MOVEC ACC1,D2
        MOVE.L D2,(A0)+
        ; add_both
        MOVEQ #0,D2
        MOVEC D2,ACC0
        MOVEC D2,ACC1
        MOVE.L #$12345678,D0
        MOVE.L #$23456788,D1
        MAAAC D0,D1,ACC0,ACC1
        LEA result_add_both,A0
        MOVEC ACC0,D2
        MOVE.L D2,(A0)+
        MOVEC ACC0,D2
        MOVE.L D2,(A0)+
        MOVEC ACC1,D2
        MOVE.L D2,(A0)+
        MOVEC ACC1,D2
        MOVE.L D2,(A0)+
        ; subtract_both
        MOVEQ #0,D2
        MOVEC D2,ACC0
        MOVEC D2,ACC1
        MOVE.L #$12345678,D0
        MOVE.L #$23456788,D1
        MSSAC D0,D1,ACC0,ACC1
        LEA result_subtract_both,A0
        MOVEC ACC0,D2
        MOVE.L D2,(A0)+
        MOVEC ACC0,D2
        MOVE.L D2,(A0)+
        MOVEC ACC1,D2
        MOVE.L D2,(A0)+
        MOVEC ACC1,D2
        MOVE.L D2,(A0)+
        ; left_shift
        MOVEQ #0,D2
        MOVEC D2,ACC0
        MOVEC D2,ACC1
        MOVE.L #$12345678,D0
        MOVE.L #$11a2b3c4,D1
        MAAC D0,D1<<,ACC0
        LEA result_left_shift,A0
        MOVEC ACC0,D2
        MOVE.L D2,(A0)+
        MOVEC ACC0,D2
        MOVE.L D2,(A0)+
        MOVEC ACC1,D2
        MOVE.L D2,(A0)+
        MOVEC ACC1,D2
        MOVE.L D2,(A0)+
        ; half_product
        MOVEQ #0,D2
        MOVEC D2,ACC0
        MOVEC D2,ACC1
        MOVE.L #$12345678,D0
        MOVE.L #$11a2b3c4,D1
        MAAC D0,D1,ACC0
        LEA result_half_product,A0
        MOVEC ACC0,D2
        MOVE.L D2,(A0)+
        MOVEC ACC0,D2
        MOVE.L D2,(A0)+
        MOVEC ACC1,D2
        MOVE.L D2,(A0)+
        MOVEC ACC1,D2
        MOVE.L D2,(A0)+
        ; high_right_shift
        MOVEQ #0,D2
        MOVEC D2,ACC0
        MOVEC D2,ACC1
        MOVE.L #$12345678,D0
        MOVE.L #$23456788,D1
        MOVEX.L D1,D17
        MAAC D0,D17>>,ACC0
        LEA result_high_right_shift,A0
        MOVEC ACC0,D2
        MOVE.L D2,(A0)+
        MOVEC ACC0,D2
        MOVE.L D2,(A0)+
        MOVEC ACC1,D2
        MOVE.L D2,(A0)+
        MOVEC ACC1,D2
        MOVE.L D2,(A0)+
        ; direct_write
        MOVEQ #0,D2
        MOVEC D2,ACC0
        MOVEC D2,ACC1
        MOVE.L #$12345678,D0
        MOVE.L #$00000000,D1
        MOVEC D0,ACC0
        LEA result_direct_write,A0
        MOVEC ACC0,D2
        MOVE.L D2,(A0)+
        MOVEC ACC0,D2
        MOVE.L D2,(A0)+
        MOVEC ACC1,D2
        MOVE.L D2,(A0)+
        MOVEC ACC1,D2
        MOVE.L D2,(A0)+
        LEA saved,A0
        DATALDM (A0)+,D17,#0
        MOVE.L (A0)+,D2
        MOVEC D2,ACC0
        MOVE.L (A0)+,D2
        MOVEC D2,ACC1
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
        MOVE.L #192,D3
        JSR -48(A6)
        MOVEQ #0,D5
        CMPI.L #192,D0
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
observed_msg:
        .byte "OBS mac_diagnostic",10,0
        .align 4
saved:
        .long 0,0,0
results:
result_original_product:
        .long 0,0,0,0
result_mixed_product:
        .long 0,0,0,0
result_add_same:
        .long 0,0,0,0
result_subtract:
        .long 0,0,0,0
result_subtract_same:
        .long 0,0,0,0
result_mixed_targets:
        .long 0,0,0,0
result_add_both:
        .long 0,0,0,0
result_subtract_both:
        .long 0,0,0,0
result_left_shift:
        .long 0,0,0,0
result_half_product:
        .long 0,0,0,0
result_high_right_shift:
        .long 0,0,0,0
result_direct_write:
        .long 0,0,0,0
        .endsection
        .place code in ram
        .output "build/mac_diagnostic.hunk", format=hunk, sections=code
.endmodule
