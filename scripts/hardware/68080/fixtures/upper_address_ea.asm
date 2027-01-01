.module main
; Upper memory bank discriminator. Both low and upper pointers are valid,
; even if hardware aliases the bank selector. Independent canaries guard stores.
        .cpu 68080
        .fpu 68080
        .region ram, $0000, $ffff
        .section code, kind=code
SysBase = 4
OpenLibrary = -552
CloseLibrary = -414
PutStr = -948
start:
        MOVEM.L D2/A2-A4/A6,-(SP)
        LEA (A8),A3
        LEA (A9),A4
        LEA upper_seed,A0
        LEA 0(A0),A8
        LEA lower_seed,A0
        LEA upper_result,A1
        LEA 0(A1),A9
        LEA lower_result,A1
        VMOVE16 (A8)+,(A9)+
        LEA (A8),A2
        LEA upper_seed_end,A0
        CMPA.L A0,A2
        BNE failed
        LEA (A9),A2
        LEA upper_result_end,A0
        CMPA.L A0,A2
        BNE failed
        LEA upper_result,A0
        CMPI.L #$01234567,(A0)+
        BNE failed
        CMPI.L #$89abcdef,(A0)+
        BNE failed
        CMPI.L #$fedcba98,(A0)+
        BNE failed
        CMPI.L #$76543210,(A0)+
        BNE failed
        CMPI.L #$c0decafe,(A0)
        BNE failed
        LEA lower_result,A0
        CMPI.L #$11111111,(A0)+
        BNE failed
        CMPI.L #$22222222,(A0)+
        BNE failed
        CMPI.L #$33333333,(A0)+
        BNE failed
        CMPI.L #$44444444,(A0)+
        BNE failed
        CMPI.L #$11223344,(A0)
        BNE failed
        ; The upper FP source is pi; lower source is -1. Both destinations
        ; are writable. A mismatch cannot write through an unseeded pointer.
        LEA fp_seed,A0
        LEA 0(A0),A8
        LEA low_fp_seed,A0
        LEA fp_result,A1
        LEA 0(A1),A9
        LEA low_fp_result,A1
        FLOAD.D (A8)+,FP17
        FSTORE.D FP17,(A9)+
        LEA (A8),A2
        LEA fp_seed_end,A0
        CMPA.L A0,A2
        BNE failed
        LEA (A9),A2
        LEA fp_result_end,A0
        CMPA.L A0,A2
        BNE failed
        LEA fp_result,A0
        CMPI.L #$400921fb,(A0)+
        BNE failed
        CMPI.L #$54442d18,(A0)+
        BNE failed
        CMPI.L #$3e3edada,(A0)
        BNE failed
        LEA low_fp_result,A0
        CMPI.L #$55667788,(A0)+
        BNE failed
        CMPI.L #$99aabbcc,(A0)+
        BNE failed
        CMPI.L #$a5a55a5a,(A0)
        BNE failed
        MOVEQ #0,D2
        LEA pass_msg,A2
        BRA report
failed:
        MOVEQ #10,D2
        LEA fail_msg,A2
report:
        LEA 0(A3),A8
        LEA 0(A4),A9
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
        MOVEM.L (SP)+,D2/A2-A4/A6
        RTS
dos_name:
        .byte "dos.library",0
pass_msg:
        .byte "PASS upper_address_ea",10,0
fail_msg:
        .byte "FAIL upper_address_ea",10,0
        .align 4
upper_seed:
        .long $01234567,$89abcdef,$fedcba98,$76543210
upper_seed_end:
        .long $abababab
lower_seed:
        .long $aaaabbbb,$ccccdddd,$eeeeffff,$00001111
upper_result:
        .long 0,0,0,0
upper_result_end:
        .long $c0decafe
lower_result:
        .long $11111111,$22222222,$33333333,$44444444,$11223344
fp_seed:
        .long $400921fb,$54442d18
fp_seed_end:
        .long $5a5a5a5a
low_fp_seed:
        .long $bff00000,0
fp_result:
        .long 0,0
fp_result_end:
        .long $3e3edada
low_fp_result:
        .long $55667788,$99aabbcc,$a5a55a5a
        .endsection
        .place code in ram
        .output "build/upper_address_ea.hunk", format=hunk, sections=code
.endmodule
