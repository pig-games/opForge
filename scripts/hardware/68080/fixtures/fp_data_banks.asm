.module main
; Diagnostic raw-word probe for an unresolved register-field interpretation.
; Current assembler intentionally rejects high D operands until this is proven.
        .cpu 68080
        .fpu 68080
        .region ram, $0000, $ffff
        .section code, kind=code
SysBase = 4
OpenLibrary = -552
CloseLibrary = -414
PutStr = -948
start:
        MOVEM.L D2/A2/A6,-(SP)
        ; Independently seed four banks. A1 points to valid but distinct memory.
        ; DATALDM's banked register selection is separately probed.
        MOVEQ #11,D1
        LEA seed_d9,A0
        DATALDM (A0),D9,#0
        LEA seed_d17,A0
        DATALDM (A0),D17,#0
        LEA seed_d25,A0
        DATALDM (A0),D25,#0
        LEA seed_two,A1
        FLOAD.D (A1),FP8
        LEA result,A0
        FLOAD.L D1,FP20
        FSTORE.D FP20,(A0)+
        ; Candidate R=0, FF=00 data EA fields: A is bit 4, EA low 4.
        ; These words are the same field mapping tested by the public KB.
        .word $fc89,$4001
        FSTORE.D FP20,(A0)+
        .word $fd81,$4001
        FSTORE.D FP20,(A0)+
        .word $fd89,$4001
        FSTORE.D FP20,(A0)+
        ; Candidate FMUL.L D17,FP8,FP24.
        .word $fd41,$880b
        FSTORE.D FP24,(A0)+
        LEA guard_after,A1
        CMPA.L A1,A0
        BNE failed
        LEA guard_before,A0
        CMPI.L #$11223344,(A0)+
        BNE failed
        ; Independently computed IEEE doubles: 11,22,33,44,66.
        LEA expected,A1
        MOVEQ #9,D0
compare:
        CMPM.L (A0)+,(A1)+
        BNE failed
        DBRA D0,compare
        CMPI.L #$c0decafe,(A0)
        BNE failed
        MOVEQ #0,D2
        LEA pass_msg,A2
        BRA report
failed:
        ; Preserve the actual five results in the receipt even on mismatch.
        LEA result,A0
        LEA observed_hex,A1
        MOVEQ #39,D2
hex_next:
        MOVEQ #0,D0
        MOVE.B (A0)+,D0
        MOVE.L D0,D1
        LSR.B #4,D1
        BSR hex_digit
        MOVE.B D1,(A1)+
        MOVE.L D0,D1
        ANDI.B #15,D1
        BSR hex_digit
        MOVE.B D1,(A1)+
        DBRA D2,hex_next
        MOVEQ #10,D2
        LEA fail_msg,A2
report:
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
        MOVEM.L (SP)+,D2/A2/A6
        RTS
hex_digit:
        CMPI.B #9,D1
        BLS digit
        ADDI.B #7,D1
digit:
        ADDI.B #48,D1
        RTS
dos_name:
        .byte "dos.library",0
pass_msg:
        .byte "PASS fp_data_banks",10,0
fail_msg:
        .byte "FAIL fp_data_banks",10,"observed: "
observed_hex:
        .byte "00000000000000000000000000000000000000000000000000000000000000000000000000000000",10,0
        .align 4
seed_d9:
        .long 22
seed_d17:
        .long 33
seed_d25:
        .long 44
seed_two:
        .long $40000000,0
expected:
        .long $40260000,0,$40360000,0,$40408000,0,$40460000,0,$40508000,0
guard_before:
        .long $11223344
result:
        .long 0,0,0,0,0,0,0,0,0,0
guard_after:
        .long $c0decafe
        .endsection
        .place code in ram
        .output "build/fp_data_banks.hunk", format=hunk, sections=code
.endmodule
