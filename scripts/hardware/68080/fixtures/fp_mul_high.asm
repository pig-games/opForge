; Standalone AmigaOS behavioral probe. Expected memory values are independent IEEE-754 constants.
        .module main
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
        ; 2.0 * 3.0 = 6.0. Seed Z with exact zero before the operation.
        LEA seed_two,A0
        FLOAD.D (A0),FP8
        LEA seed_three,A0
        FLOAD.D (A0),FP16
        LEA seed_zero,A0
        FLOAD.D (A0),FP24
        FMUL FP8,FP16,FP24
        FBEQ failed
        LEA result,A0
        FSTORE.D FP24,(A0)
        CMP.L #$40180000,(A0)+
        BNE failed
        TST.L (A0)+
        BNE failed
        CMP.L #$c0decafe,(A0)
        BNE failed
        LEA guard_before,A0
        CMP.L #$11223344,(A0)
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
        MOVEM.L (SP)+,D2/A2/A6
        RTS
dos_name:
        .byte "dos.library",0
pass_msg:
        .byte "PASS fp_mul_high",10,0
fail_msg:
        .byte "FAIL fp_mul_high",10,0
        .align 4
seed_two:
        .long $40000000,0
seed_three:
        .long $40080000,0
seed_zero:
        .long 0,0
guard_before:
        .long $11223344
result:
        .long 0,0
        .long $c0decafe
        .endsection
        .place code in ram
        .output "build/fp_mul_high.hunk", format=hunk, sections=code
        .endmodule
