.module main
; Diagnostic: determine the PC base of two-word current FPU opcodes.
; Raw instruction words and label differences deliberately avoid using the
; assembler's contested PC-relative FPU fixup. D1=0 so scaling is irrelevant.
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
        MOVEQ #0,D1
        LEA result,A0
        ; FLOAD.L brief(PC,D1.W),FP1. The format word is after both opcode words.
        .word $fc3b,$1001
brief_ea:
        .byte $10,brief_target-brief_ea
        FSTORE.L FP1,(A0)+
        BRA brief_done
        .word $abcd
brief_target:
        .long 37
        .word $1234
brief_done:
        ; FLOAD.L full(PC,D1.W),FP1; signed word base displacement.
        .word $fc3b,$1001
full_ea:
        .word $1120,full_target-full_ea
        FSTORE.L FP1,(A0)+
        BRA full_done
        .word $abcd
full_target:
        .long 37
        .word $1234
full_done:
        ; Conventional single-word PC-relative LEA is an independent sanity check.
        LEA brief_target(PC),A1
        CMPI.L #37,(A1)
        BNE failed
        LEA result,A0
        CMPI.L #37,(A0)+
        BNE failed
        CMPI.L #37,(A0)+
        BNE failed
        CMPI.L #$c0decafe,(A0)
        BNE failed
        MOVEQ #0,D2
        LEA pass_msg,A2
        BRA report
failed:
        ; Preserve both raw integer results even on mismatch.
        LEA result,A0
        LEA observed_hex,A1
        MOVEQ #7,D2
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
        .byte "PASS fp_pc_base",10,0
fail_msg:
        .byte "FAIL fp_pc_base",10,"observed: "
observed_hex:
        .byte "0000000000000000",10,0
        .align 4
result:
        .long 0,0,$c0decafe
        .endsection
        .place code in ram
        .output "build/fp_pc_base.hunk", format=hunk, sections=code
.endmodule
