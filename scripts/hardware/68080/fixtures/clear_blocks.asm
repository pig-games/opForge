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
        ; Deliberately odd address. Clear 8 then 16 bytes, preserve flags and guards.
        LEA payload,A0
        MOVEQ #31,D0
        MOVE D0,CCR
        CLR8 (A0)+
        MOVE CCR,D1
        ANDI.W #$1f,D1
        CMPI.W #$1f,D1
        BNE failed
        LEA middle,A1
        CMPA.L A1,A0
        BNE failed
        MOVEQ #21,D0
        MOVE D0,CCR
        CLR16 (A0)+
        MOVE CCR,D1
        ANDI.W #$1f,D1
        CMPI.W #$15,D1
        BNE failed
        LEA guard_after,A1
        CMPA.L A1,A0
        BNE failed
        LEA guard_before,A0
        CMPI.B #$a5,(A0)+
        BNE failed
        MOVEQ #5,D1
check_bytes:
        CMPI.L #0,(A0)+
        BNE failed
        DBRA D1,check_bytes
        CMPI.B #$5a,(A0)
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
        .byte "PASS clear_blocks",10,0
fail_msg:
        .byte "FAIL clear_blocks",10,0
        .align 4
guard_before:
        .byte $a5
payload:
        .long $01234567,$89abcdef
middle:
        .long $fedcba98,$76543210,$10203040,$50607080
guard_after:
        .byte $5a
        .endsection
        .place code in ram
        .output "build/clear_blocks.hunk", format=hunk, sections=code
.endmodule
