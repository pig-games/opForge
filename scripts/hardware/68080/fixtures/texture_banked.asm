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
        MOVEM.L D2-D3/A2-A4/A6,-(SP)
        ; Two distinct stride registers; target pixel offset 17, decoy 35.
        MOVEQ #16,D2
        MOVE.L #$55667788,D3
        LEA stride,A0
        DATALDM (A0),D18,#0
        LEA initial_data,A0
        DATALDM (A0),D19,#0
        LEA texture,A2
        MOVEA.L #$00038000,A3
        MOVEA.L #$00024000,A4
        TEX (A2,A3,A4*D18),D19
        LEA sampled,A0
        DATASTM D19,#0,(A0)
        MOVE.L (A0),D0
        ANDI.L #$ff,D0
        CMPI.L #$7b,D0
        BNE failed
        CMPI.L #$55667788,D3
        BNE failed
        LEA store_value,A0
        DATALDM (A0),D19,#0
        REX D19,(A2,A3,A4*D18)
        LEA texture,A0
        CMPI.B #$11,16(A0)
        BNE failed
        CMPI.B #$a5,17(A0)
        BNE failed
        CMPI.B #$22,18(A0)
        BNE failed
        CMPI.B #$3c,35(A0)
        BNE failed
        CMPI.L #$55667788,D3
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
        MOVEM.L (SP)+,D2-D3/A2-A4/A6
        RTS
dos_name:
        .byte "dos.library",0
pass_msg:
        .byte "PASS texture_banked",10,0
fail_msg:
        .byte "FAIL texture_banked",10,0
        .align 4
stride:
        .long 7
initial_data:
        .long $aabbccdd
store_value:
        .long $112233a5
sampled:
        .long 0
texture:
        .fill byte,16,0
        .byte $11,$7b,$22
        .fill byte,16,0
        .byte $3c
        .fill byte,28,0
        .endsection
        .place code in ram
        .output "build/texture_banked.hunk", format=hunk, sections=code
.endmodule
