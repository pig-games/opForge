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
        MOVEM.L D1-D3/A2/A6,-(SP)
        ; Independent long arithmetic inputs and bank canaries.
        MOVEQ #11,D1
        MOVEQ #13,D3
        LEA three,A0
        DATALDM (A0),D17,#0
        LEA mul_seed,A0
        DATALDM (A0),D19,#0
        MULU.L D17,D19
        LEA result,A0
        DATASTM D19,#0,(A0)+
        LEA mul_seed,A1
        DATALDM (A1),D19,#0
        MULS.L D17,D19
        DATASTM D19,#0,(A0)+
        LEA five,A1
        DATALDM (A1),D17,#0
        LEA unsigned_div,A1
        DATALDM (A1),D19,#0
        MOVE.L #$13579bdf,D0
        DIVU.L D17,D19
        CMPI.L #$13579bdf,D0
        BNE failed
        DATASTM D19,#0,(A0)+
        LEA signed_div,A1
        DATALDM (A1),D19,#0
        MOVE.L #$2468ace0,D0
        DIVS.L D17,D19
        CMPI.L #$2468ace0,D0
        BNE failed
        DATASTM D19,#0,(A0)+
        LEA guard_after,A1
        CMPA.L A1,A0
        BNE failed
        CMPI.L #11,D1
        BNE failed
        CMPI.L #13,D3
        BNE failed
        LEA guard_before,A0
        CMPI.L #$11223344,(A0)+
        BNE failed
        CMPI.L #$80000009,(A0)+
        BNE failed
        CMPI.L #$80000009,(A0)+
        BNE failed
        CMPI.L #7,(A0)+
        BNE failed
        CMPI.L #-7,(A0)+
        BNE failed
        CMPI.L #$c0decafe,(A0)
        BNE failed
        MOVEQ #0,D2
        LEA pass_msg,A2
        BRA report
failed:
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
        MOVEM.L (SP)+,D1-D3/A2/A6
        RTS
dos_name:
        .byte "dos.library",0
pass_msg:
        .byte "PASS long_arithmetic_single",10,0
fail_msg:
        .byte "FAIL long_arithmetic_single",10,0
        .align 4
three:
        .long 3
five:
        .long 5
mul_seed:
        .long $80000003
unsigned_div:
        .long 37
signed_div:
        .long -37
guard_before:
        .long $11223344
result:
        .long 0,0,0,0
guard_after:
        .long $c0decafe
        .endsection
        .place code in ram
        .output "build/long_arithmetic_single.hunk", format=hunk, sections=code
.endmodule
