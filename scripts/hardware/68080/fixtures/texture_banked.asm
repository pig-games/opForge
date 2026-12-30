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
        MOVEM.L D2-D6/A2-A6,-(SP)
        MOVEX.L D18,D5
        MOVEX.L D19,D6
        LEA (A10),A5
        ; A10 can select upper coordinates. Keep the fixture standalone
        ; and use the same bounded A11/A12 decoys as texture_limits.i.
        LEA (A11),A0
        LEA (A12),A1
        MOVEM.L A0-A1,-(SP)
        MOVEA.L #$00028000,A0
        LEA 0(A0),A11
        MOVEA.L #$00014000,A0
        LEA 0(A0),A12
        ; Address coordinates are 3.5 and 2.25, data-register decoys
        ; are 5 and 3. All eight coordinates/stride combinations are distinct,
        ; and stay within a guarded 64-byte texture. Expected offset = 17;
        ; a D/A selector or stride-bank error accesses a different byte.
        MOVEQ #16,D2
        MOVE.L #$00050000,D3
        MOVE.L #$00030000,D4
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
        CMPI.L #$00050000,D3
        BNE failed
        CMPI.L #$00030000,D4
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
        CMPI.B #$81,19(A0)
        BNE failed
        CMPI.B #$82,24(A0)
        BNE failed
        CMPI.B #$83,26(A0)
        BNE failed
        CMPI.B #$3c,35(A0)
        BNE failed
        CMPI.B #$84,37(A0)
        BNE failed
        CMPI.B #$85,51(A0)
        BNE failed
        CMPI.B #$86,53(A0)
        BNE failed
        ; A10 and A2 are independent, safe texture bases. The upper
        ; bank must select the second texture, not the lower one.
        LEA texture_upper,A0
        LEA 0(A0),A10
        TEX (A10,A3,A4*D18),D19
        LEA sampled,A0
        DATASTM D19,#0,(A0)
        MOVE.L (A0),D0
        ANDI.L #$ff,D0
        CMPI.L #$6d,D0
        BNE failed
        CMPI.L #$00050000,D3
        BNE failed
        CMPI.L #$00030000,D4
        BNE failed
        LEA upper_store_value,A0
        DATALDM (A0),D19,#0
        REX D19,(A10,A3,A4*D18)
        LEA texture_upper,A0
        CMPI.B #$c6,17(A0)
        BNE failed
        CMPI.B #$71,16(A0)
        BNE failed
        CMPI.B #$72,18(A0)
        BNE failed
        CMPI.B #$c1,19(A0)
        BNE failed
        CMPI.B #$c2,24(A0)
        BNE failed
        CMPI.B #$c3,26(A0)
        BNE failed
        CMPI.B #$7c,35(A0)
        BNE failed
        CMPI.B #$c4,37(A0)
        BNE failed
        CMPI.B #$c5,51(A0)
        BNE failed
        CMPI.B #$c6,53(A0)
        BNE failed
        CMPI.B #$a5,-1(A0)
        BNE failed
        CMPI.B #$5a,64(A0)
        BNE failed
        LEA texture,A0
        CMPI.B #$a5,17(A0)
        BNE failed
        CMPI.B #$a5,-1(A0)
        BNE failed
        CMPI.B #$5a,64(A0)
        BNE failed
        CMPI.L #$00050000,D3
        BNE failed
        CMPI.L #$00030000,D4
        BNE failed
        MOVEQ #0,D2
        LEA pass_msg,A2
        BRA report
failed:
        MOVEQ #10,D2
        LEA fail_msg,A2
report:
        MOVEM.L (SP)+,A0-A1
        LEA 0(A0),A11
        LEA 0(A1),A12
        LEA 0(A5),A10
        MOVEX.L D5,D18
        MOVEX.L D6,D19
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
        MOVEM.L (SP)+,D2-D6/A2-A6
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
upper_store_value:
        .long $112233c6
sampled:
        .long 0
        .byte $a5
texture:
        .byte $00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00
        .byte $11,$7b,$22,$81,$00,$00,$00,$00,$82,$00,$83,$00,$00,$00,$00,$00
        .byte $00,$00,$00,$3c,$00,$84,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00
        .byte $00,$00,$00,$85,$00,$86,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00
        .byte $5a
        .byte $a5
texture_upper:
        .byte $00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00
        .byte $71,$6d,$72,$c1,$00,$00,$00,$00,$c2,$00,$c3,$00,$00,$00,$00,$00
        .byte $00,$00,$00,$7c,$00,$c4,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00
        .byte $00,$00,$00,$c5,$00,$c6,$00,$00,$00,$00,$00,$00,$00,$00,$00,$00
        .byte $5a
        .endsection
        .place code in ram
        .output "build/texture_banked.hunk", format=hunk, sections=code
.endmodule
