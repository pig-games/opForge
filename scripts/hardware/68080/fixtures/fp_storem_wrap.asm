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
        ; Two registers, start at FP31, wrap to FP0. Check order, +16 and guards.
        LEA seed_high,A0
        FLOAD.D (A0),FP31
        LEA seed_low,A0
        FLOAD.D (A0),FP0
        LEA result,A0
        FSTOREM.D FP31,#1,(A0)+
        LEA guard_after,A1
        CMPA.L A1,A0
        BNE failed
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
        ; Full count loads starting at FP7; storing from FP0 must rotate
        ; the independent seed by 25 entries (not merely repeat a roundtrip).
        LEA full_seed,A0
        FLOADM.D (A0)+,FP7,#31
        LEA full_seed_end,A1
        CMPA.L A1,A0
        BNE failed
        LEA full_result_end,A0
        FSTOREM.D FP0,#31,-(A0)
        LEA full_result,A1
        CMPA.L A1,A0
        BNE failed
        LEA full_seed+25*8,A1
        MOVEQ #13,D0
compare_tail:
        CMPM.L (A0)+,(A1)+
        BNE failed
        DBRA D0,compare_tail
        LEA full_seed,A1
        MOVEQ #49,D0
compare_head:
        CMPM.L (A0)+,(A1)+
        BNE failed
        DBRA D0,compare_head
        CMPI.L #$a5a55a5a,(A0)
        BNE failed
        LEA full_guard_before,A0
        CMPI.L #$5a5aa5a5,(A0)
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
        .byte "PASS fp_storem_wrap",10,0
fail_msg:
        .byte "FAIL fp_storem_wrap",10,0
        .align 4
seed_high:
        .long $400921fb,$54442d18
seed_low:
        .long $bff00000,0
guard_before:
        .long $11223344
result:
        .long 0,0,0,0
guard_after:
        .long $c0decafe
full_seed:
        .long $3ff00000,$10203040
        .long $3ff10000,$10203041
        .long $3ff20000,$10203042
        .long $3ff30000,$10203043
        .long $3ff40000,$10203044
        .long $3ff50000,$10203045
        .long $3ff60000,$10203046
        .long $3ff70000,$10203047
        .long $3ff80000,$10203048
        .long $3ff90000,$10203049
        .long $3ffa0000,$1020304a
        .long $3ffb0000,$1020304b
        .long $3ffc0000,$1020304c
        .long $3ffd0000,$1020304d
        .long $3ffe0000,$1020304e
        .long $3fff0000,$1020304f
        .long $40000000,$10203050
        .long $40010000,$10203051
        .long $40020000,$10203052
        .long $40030000,$10203053
        .long $40040000,$10203054
        .long $40050000,$10203055
        .long $40060000,$10203056
        .long $40070000,$10203057
        .long $40080000,$10203058
        .long $40090000,$10203059
        .long $400a0000,$1020305a
        .long $400b0000,$1020305b
        .long $400c0000,$1020305c
        .long $400d0000,$1020305d
        .long $400e0000,$1020305e
        .long $400f0000,$1020305f
full_seed_end:
full_guard_before:
        .long $5a5aa5a5
full_result:
        .long 0,0,0,0,0,0,0,0
        .long 0,0,0,0,0,0,0,0
        .long 0,0,0,0,0,0,0,0
        .long 0,0,0,0,0,0,0,0
        .long 0,0,0,0,0,0,0,0
        .long 0,0,0,0,0,0,0,0
        .long 0,0,0,0,0,0,0,0
        .long 0,0,0,0,0,0,0,0
full_result_end:
        .long $a5a55a5a
        .endsection
        .place code in ram
        .output "build/fp_storem_wrap.hunk", format=hunk, sections=code
.endmodule
