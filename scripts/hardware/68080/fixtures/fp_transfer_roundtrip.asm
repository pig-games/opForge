.module main
; Standalone AmigaOS behavioral probe. Expected memory values are independent IEEE-754 constants.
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
        ; Seed FP15 and FP31 with different values, including nonzero low bits.
        LEA seed_low,A0
        FLOAD.D (A0),FP15
        LEA seed_high,A0
        FLOAD.D (A0)+,FP31
        LEA seed_high_end,A1
        CMPA.L A1,A0
        BNE failed
        LEA result,A0
        FSTORE.D FP31,(A0)+
        LEA result_low,A1
        CMPA.L A1,A0
        BNE failed
        FSTORE.D FP15,(A0)
        LEA result,A0
        CMPI.L #$400921fb,(A0)+
        BNE failed
        CMPI.L #$54442d18,(A0)+
        BNE failed
        CMPI.L #$bff00000,(A0)+
        BNE failed
        TST.L (A0)+
        BNE failed
        CMPI.L #$c0decafe,(A0)
        BNE failed
        LEA guard_before,A0
        CMPI.L #$11223344,(A0)
        BNE failed
        ; Direct FP-register copies, both low and upper register banks.
        FLOAD FP15,FP2
        FLOAD.D FP31,FP18
        LEA result,A0
        FSTORE.D FP2,(A0)+
        FSTORE.D FP18,(A0)
        LEA result,A0
        CMPI.L #$bff00000,(A0)+
        BNE failed
        TST.L (A0)+
        BNE failed
        CMPI.L #$400921fb,(A0)+
        BNE failed
        CMPI.L #$54442d18,(A0)+
        BNE failed
        CMPI.L #$c0decafe,(A0)
        BNE failed
        ; Two adjacent 64-bit inputs, scale four with index two selects
        ; seed_high. Compare bits without changing the saved input.
        LEA seed_low,A0
        MOVEQ #2,D1
        FLOAD.D 0(A0,D1.W*4),FP20
        LEA seed_low,A1
        CMPA.L A1,A0
        BNE failed
        LEA result,A0
        FSTORE.D FP20,(A0)
        CMPI.L #$400921fb,(A0)+
        BNE failed
        CMPI.L #$54442d18,(A0)+
        BNE failed
        ; Round toward zero, independent positive and negative fractional
        ; inputs. 2^31 requires unsigned long rather than signed saturation.
        LEA round_inputs,A0
        FLOAD.D (A0)+,FP18
        FSTORERZ.L FP18,D1
        CMPI.L #3,D1
        BNE failed
        FLOAD.D (A0)+,FP18
        FSTORERZ.L FP18,D1
        CMPI.L #-3,D1
        BNE failed
        FLOAD.D (A0),FP20
        LEA round_result,A1
        FSTOREURZ.L FP20,(A1)+
        LEA round_guard,A0
        CMPA.L A0,A1
        BNE failed
        LEA round_result,A0
        CMPI.L #$80000000,(A0)+
        BNE failed
        CMPI.L #$d0c0b0a0,(A0)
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
        .byte "PASS fp_transfer_roundtrip",10,0
fail_msg:
        .byte "FAIL fp_transfer_roundtrip",10,0
        .align 4
seed_low:
        .long $bff00000,0
seed_high:
        .long $400921fb,$54442d18
seed_high_end:
guard_before:
        .long $11223344
result:
        .long 0,0
result_low:
        .long 0,0
        .long $c0decafe
round_inputs:
        .long $400f3333,$33333333,$c00f3333,$33333333,$41e00000,0
round_result:
        .long 0
round_guard:
        .long $d0c0b0a0
        .endsection
        .place code in ram
        .output "build/fp_transfer_roundtrip.hunk", format=hunk, sections=code
.endmodule
