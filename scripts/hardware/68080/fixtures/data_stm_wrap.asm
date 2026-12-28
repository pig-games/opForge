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
        MOVEM.L D2/A2-A5/A6,-(SP)
        LEA (A10),A4
        LEA (A11),A5
        ; Distinct 32-bit values in D31 and D0; verify wrap, +8 and canaries.
        LEA seed,A0
        DATALDM (A0)+,D31,#1
        LEA seed_end,A1
        CMPA.L A1,A0
        BNE failed
        LEA result,A0
        DATASTM D31,#1,(A0)+
        LEA guard_after,A1
        CMPA.L A1,A0
        BNE failed
        LEA result,A0
        CMPI.L #$13579bdf,(A0)+
        BNE failed
        CMPI.L #$2468ace0,(A0)+
        BNE failed
        CMPI.L #$c0decafe,(A0)
        BNE failed
        LEA guard_before,A0
        CMPI.L #$11223344,(A0)
        BNE failed
        ; Verify the address file with independent inputs and destinations.
        MOVEA.L #$11223344,A2
        MOVEA.L #$22334455,A3
        LEA result,A0
        ADDRSTM A2,#1,(A0)+
        LEA guard_after,A1
        CMPA.L A1,A0
        BNE failed
        LEA result,A0
        CMPI.L #$11223344,(A0)+
        BNE failed
        CMPI.L #$22334455,(A0)+
        BNE failed
        CMPI.L #$c0decafe,(A0)
        BNE failed
        LEA seed,A0
        ADDRLDM (A0)+,A10,#1
        LEA seed_end,A1
        CMPA.L A1,A0
        BNE failed
        LEA (A10),A1
        CMPA.L #$13579bdf,A1
        BNE failed
        LEA (A11),A1
        CMPA.L #$2468ace0,A1
        BNE failed
        CMPA.L #$11223344,A2
        BNE failed
        CMPA.L #$22334455,A3
        BNE failed
        LEA guard_before,A0
        CMPI.L #$11223344,(A0)
        BNE failed
        MOVEQ #0,D2
        LEA pass_msg,A2
        BRA report
failed:
        MOVEQ #10,D2
        LEA fail_msg,A2
report:
        LEA 0(A4),A10
        LEA 0(A5),A11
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
        MOVEM.L (SP)+,D2/A2-A5/A6
        RTS
dos_name:
        .byte "dos.library",0
pass_msg:
        .byte "PASS data_stm_wrap",10,0
fail_msg:
        .byte "FAIL data_stm_wrap",10,0
        .align 4
seed:
        .long $13579bdf,$2468ace0
seed_end:
guard_before:
        .long $11223344
result:
        .long 0,0
guard_after:
        .long $c0decafe
        .endsection
        .place code in ram
        .output "build/data_stm_wrap.hunk", format=hunk, sections=code
.endmodule
