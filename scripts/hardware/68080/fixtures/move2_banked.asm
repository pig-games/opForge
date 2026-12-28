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
        MOVE.L #$a5a55a5a,D1
        MOVE.L #$cafe1234,D3
        LEA seed,A2
        MOVE2.L (A2)+,.pair(D17,D27)
        LEA seed_end,A0
        CMPA.L A0,A2
        BNE failed
        CMPI.L #$a5a55a5a,D1
        BNE failed
        CMPI.L #$cafe1234,D3
        BNE failed
        LEA sampled,A0
        DATASTM D17,#0,(A0)+
        DATASTM D27,#0,(A0)+
        LEA sampled,A0
        CMPI.L #$12345678,(A0)+
        BNE failed
        CMPI.L #$fedcba98,(A0)
        BNE failed
        LEA result,A2
        MOVE2.L .pair(D17,D27),(A2)+
        LEA guard_after,A0
        CMPA.L A0,A2
        BNE failed
        LEA guard_before,A0
        CMPI.L #$11223344,(A0)+
        BNE failed
        CMPI.L #$12345678,(A0)+
        BNE failed
        CMPI.L #$fedcba98,(A0)+
        BNE failed
        CMPI.L #$c0decafe,(A0)
        BNE failed
        ; Omitted zero displacement in scaled source; neither EA updates A2.
        LEA seed_scaled,A2
        MOVEQ #1,D2
        MOVE2.L (A2,D2.L*4),.pair(D17,D27)
        LEA seed_scaled,A0
        CMPA.L A0,A2
        BNE failed
        LEA guard_before,A2
        MOVE2.L .pair(D17,D27),4(A2)
        LEA guard_before,A0
        CMPA.L A0,A2
        BNE failed
        CMPI.L #$11223344,(A0)+
        BNE failed
        CMPI.L #$01020304,(A0)+
        BNE failed
        CMPI.L #$a0b0c0d0,(A0)+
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
        .byte "PASS move2_banked",10,0
fail_msg:
        .byte "FAIL move2_banked",10,0
        .align 4
seed:
        .long $12345678,$fedcba98
seed_end:
seed_scaled:
        .long $99887766,$01020304,$a0b0c0d0
sampled:
        .long 0,0
guard_before:
        .long $11223344
result:
        .long 0,0
guard_after:
        .long $c0decafe
        .endsection
        .place code in ram
        .output "build/move2_banked.hunk", format=hunk, sections=code
.endmodule
