.module main
; Chained integer, FPU and AMMX checks on Core 13020.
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
        DATASTM D11,#0,(A0)+
        DATASTM D20,#0,(A0)+
        DATASTM D28,#0,(A0)+
        DATASTM D31,#0,(A0)+
        FSTORE.D FP2,(A0)+
        FSTORE.D FP18,(A0)+
        VSTOREM V17,#0,(A0)+
        VSTOREM V18,#0,(A0)+
        LEA seeds,A0
        DATALDM (A0)+,D9,#0
        DATALDM (A0)+,D11,#0
        DATALDM (A0)+,D20,#0
        DATALDM (A0)+,D28,#0
        DATALDM (A0)+,D31,#0
        FLOAD.D (A0)+,FP18
        FLOAD.D (A0)+,FP2
        MOVEQ #1,D1
        MOVEQ #3,D3
        MOVEQ #4,D4
        MOVE.L #$10000,D7
        ; Zero byte but nonzero long. DBNE.L must cross the word boundary.
        EOR.B D11,D20
        DBNE.L D31,byte_ok
        BRA failed
byte_ok:
        BNE failed
        ; Negative word with a positive long. True DBMI must leave D31 alone.
        EOR.W D28,D9
        DBMI.W D31,failed
        BPL failed
        EOR.L D9,D20
        DBPL.L D31,long_ok
        BRA failed
long_ok:
        BPL failed
        EOR.L D20,D11
        CMPI.L #1,D1
        BNE failed
        CMPI.L #3,D3
        BNE failed
        CMPI.L #4,D4
        BNE failed
        CMPI.L #$10000,D7
        BNE failed
        LEA actual,A1
        DATASTM D9,#0,(A1)+
        DATASTM D11,#0,(A1)+
        DATASTM D20,#0,(A1)+
        DATASTM D28,#0,(A1)+
        DATASTM D31,#0,(A1)+
        ; FP18 < FP2. False GT decrements D7 and branches.
        FCMP FP2,FP18
        FDBGT.L D7,less
        BRA failed
less:
        CMPI.L #$ffff,D7
        BNE failed
        FSTORERZ.L FP18,D0
        FSTOREURZ.L FP2,D1
        CMPI.L #-13,D0
        BNE failed
        CMPI.L #$fffffffe,D1
        BNE failed
        ; Use -13 in every long. The high bit of the result must be clear.
        SPLATL D0,V17
        VLSR1 V17,V18
        VSTOREM V18,#0,(A1)+
        LEA masked,A0
        CMPA.L A0,A1
        BNE failed
        ; D20.W = $7F00 enables only offsets 1 through 7.
        STOREMASK V18,D20,(A1)+
        LEA after,A0
        CMPA.L A0,A1
        BNE failed
        LEA before,A0
        LEA expected,A1
        MOVEQ #14,D0
compare:
        CMPM.L (A0)+,(A1)+
        BNE failed
        DBRA D0,compare
        MOVEQ #0,D2
        LEA pass_msg,A2
        BRA report
failed:
        MOVEQ #10,D2
        LEA fail_msg,A2
report:
        LEA saved,A0
        DATALDM (A0)+,D9,#0
        DATALDM (A0)+,D11,#0
        DATALDM (A0)+,D20,#0
        DATALDM (A0)+,D28,#0
        DATALDM (A0)+,D31,#0
        FLOAD.D (A0)+,FP2
        FLOAD.D (A0)+,FP18
        VLOADM (A0)+,V17,#0
        VLOADM (A0)+,V18,#0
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
        MOVEM.L (SP)+,D2-D7/A2-A6
        RTS
dos_name:
        .byte "dos.library",0
output_name:
        .byte "output.bin",0
pass_msg:
        .byte "PASS banked_conditions",10
pass_end:
        .byte 0
fail_msg:
        .byte "FAIL banked_conditions",10,0
        .align 4
saved:
        .for 17
        .long 0
        .endfor
seeds:
        .long $55aa7f04,$102030f0,$a1b2c3f0,$1122c304,$00010000
        .long $c02b0000,0,$41efffff,$ffd80000
before:
        .long $a5a5a5a5
actual:
        .for 9
        .long $cccccccc
        .endfor
masked:
        .long $cccccccc,$cccccccc,$cccccccc,$cccccccc
after:
        .long $5a5a5a5a
expected:
        .long $a5a5a5a5
        .long $55aabc00,$e4384ff0,$f4187f00,$1122c304,$0000fffe
        .long $7ffffff9,$fffffff9,$fffffff9,$fffffff9
        .long $ccfffff9,$fffffff9,$cccccccc,$cccccccc
        .long $5a5a5a5a
        .endsection
        .place code in ram
        .output "build/banked_conditions.hunk", format=hunk, sections=code
.endmodule
