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
        MOVEM.L D2/A2/A6,-(SP)
        ; Distinct 128-bit values in V31 and V0; verify wrap, +32 and canaries.
        LEA seed,A0
        VLOADM (A0)+,V31,#1
        LEA seed_end,A1
        CMPA.L A1,A0
        BNE failed
        LEA result,A0
        VSTOREM V31,#1,(A0)+
        LEA guard_after,A1
        CMPA.L A1,A0
        BNE failed
        LEA result,A0
        CMPI.L #$01234567,(A0)+
        BNE failed
        CMPI.L #$89abcdef,(A0)+
        BNE failed
        CMPI.L #$fedcba98,(A0)+
        BNE failed
        CMPI.L #$76543210,(A0)+
        BNE failed
        CMPI.L #$10203040,(A0)+
        BNE failed
        CMPI.L #$50607080,(A0)+
        BNE failed
        CMPI.L #$90a0b0c0,(A0)+
        BNE failed
        CMPI.L #$d0e0f001,(A0)+
        BNE failed
        CMPI.L #$c0decafe,(A0)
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
        .byte "PASS vector_storem_wrap",10,0
fail_msg:
        .byte "FAIL vector_storem_wrap",10,0
        .align 4
seed:
        .long $01234567,$89abcdef,$fedcba98,$76543210,$10203040,$50607080,$90a0b0c0,$d0e0f001
seed_end:
guard_before:
        .long $11223344
result:
        .long 0,0,0,0,0,0,0,0
guard_after:
        .long $c0decafe
        .endsection
        .place code in ram
        .output "build/vector_storem_wrap.hunk", format=hunk, sections=code
.endmodule
