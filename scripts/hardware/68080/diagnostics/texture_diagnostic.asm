.module main
; Diagnostic, not a qualification pass. Read-only TEX matrix with bounded
; register decoys; raw results go to output.bin.
; Reserved WIDTH bits are literal diagnostic controls only. Do not run
; these on a new core without first confirming their behavior and safety.
        .cpu 68080
        .fpu 68080
        .region ram, $0000, $ffff
        .section code, kind=code
SysBase = 4
OpenLibrary = -552
CloseLibrary = -414
PutStr = -948
        .include "texture_limits.i"
start:
        MOVEM.L D2-D7/A2-A6,-(SP)
        LEA (A10),A5
        .BoundUpperXY
        .SeedD1Aliases
        DATASTM D10,#0,(A0)+
        DATASTM D11,#0,(A0)+
        DATASTM D18,#0,(A0)+
        DATASTM D19,#0,(A0)+
        DATASTM D26,#0,(A0)+
        DATASTM D27,#0,(A0)+
        LEA texture,A2
        LEA texture_upper,A0
        LEA 0(A0),A10
        ; low_integer
        MOVEQ #16,D2
        MOVE.L #$00050000,D3
        MOVE.L #$00030000,D4
        MOVE.L #$112233dd,D1
        LEA decoys,A0
        DATALDM (A0)+,D10,#1
        DATALDM (A0)+,D18,#1
        DATALDM (A0)+,D26,#1
        MOVEA.L #$00030000,A3
        MOVEA.L #$00020000,A4
        TEX (A2,A3,A4*D2),D1
        LEA result_low_integer,A0
        MOVE.L D1,(A0)+
        MOVE.L D3,(A0)+
        DATASTM D11,#0,(A0)+
        DATASTM D19,#0,(A0)+
        DATASTM D27,#0,(A0)+
        ; low_fractional
        MOVEQ #16,D2
        MOVE.L #$00050000,D3
        MOVE.L #$00030000,D4
        MOVE.L #$112233dd,D1
        LEA decoys,A0
        DATALDM (A0)+,D10,#1
        DATALDM (A0)+,D18,#1
        DATALDM (A0)+,D26,#1
        MOVEA.L #$00038000,A3
        MOVEA.L #$00024000,A4
        TEX (A2,A3,A4*D2),D1
        LEA result_low_fractional,A0
        MOVE.L D1,(A0)+
        MOVE.L D3,(A0)+
        DATASTM D11,#0,(A0)+
        DATASTM D19,#0,(A0)+
        DATASTM D27,#0,(A0)+
        ; middle_stride
        MOVEQ #16,D2
        MOVE.L #$00050000,D3
        MOVE.L #$00030000,D4
        MOVE.L #$112233dd,D1
        LEA decoys,A0
        DATALDM (A0)+,D10,#1
        DATALDM (A0)+,D18,#1
        DATALDM (A0)+,D26,#1
        MOVEA.L #$00038000,A3
        MOVEA.L #$00024000,A4
        .word $fe32,$a13e,$4003  ; raw WIDTH field 10
        LEA result_middle_stride,A0
        MOVE.L D1,(A0)+
        MOVE.L D3,(A0)+
        DATASTM D11,#0,(A0)+
        DATASTM D19,#0,(A0)+
        DATASTM D27,#0,(A0)+
        ; high_stride
        MOVEQ #16,D2
        MOVE.L #$00050000,D3
        MOVE.L #$00030000,D4
        MOVE.L #$112233dd,D1
        LEA decoys,A0
        DATALDM (A0)+,D10,#1
        DATALDM (A0)+,D18,#1
        DATALDM (A0)+,D26,#1
        MOVEA.L #$00038000,A3
        MOVEA.L #$00024000,A4
        .word $feb2,$213e,$4003  ; raw WIDTH field 18
        LEA result_high_stride,A0
        MOVE.L D1,(A0)+
        MOVE.L D3,(A0)+
        DATASTM D11,#0,(A0)+
        DATASTM D19,#0,(A0)+
        DATASTM D27,#0,(A0)+
        ; middle_destination
        MOVEQ #16,D2
        MOVE.L #$00050000,D3
        MOVE.L #$00030000,D4
        MOVE.L #$112233dd,D1
        LEA decoys,A0
        DATALDM (A0)+,D10,#1
        DATALDM (A0)+,D18,#1
        DATALDM (A0)+,D26,#1
        MOVEA.L #$00038000,A3
        MOVEA.L #$00024000,A4
        TEX (A2,A3,A4*D2),D11
        LEA result_middle_destination,A0
        MOVE.L D1,(A0)+
        MOVE.L D3,(A0)+
        DATASTM D11,#0,(A0)+
        DATASTM D19,#0,(A0)+
        DATASTM D27,#0,(A0)+
        ; high_destination
        MOVEQ #16,D2
        MOVE.L #$00050000,D3
        MOVE.L #$00030000,D4
        MOVE.L #$112233dd,D1
        LEA decoys,A0
        DATALDM (A0)+,D10,#1
        DATALDM (A0)+,D18,#1
        DATALDM (A0)+,D26,#1
        MOVEA.L #$00038000,A3
        MOVEA.L #$00024000,A4
        TEX (A2,A3,A4*D2),D19
        LEA result_high_destination,A0
        MOVE.L D1,(A0)+
        MOVE.L D3,(A0)+
        DATASTM D11,#0,(A0)+
        DATASTM D19,#0,(A0)+
        DATASTM D27,#0,(A0)+
        ; both_high
        MOVEQ #16,D2
        MOVE.L #$00050000,D3
        MOVE.L #$00030000,D4
        MOVE.L #$112233dd,D1
        LEA decoys,A0
        DATALDM (A0)+,D10,#1
        DATALDM (A0)+,D18,#1
        DATALDM (A0)+,D26,#1
        MOVEA.L #$00038000,A3
        MOVEA.L #$00024000,A4
        .word $fef2,$233e,$4003  ; raw WIDTH field 18
        LEA result_both_high,A0
        MOVE.L D1,(A0)+
        MOVE.L D3,(A0)+
        DATASTM D11,#0,(A0)+
        DATASTM D19,#0,(A0)+
        DATASTM D27,#0,(A0)+
        ; both_top
        MOVEQ #16,D2
        MOVE.L #$00050000,D3
        MOVE.L #$00030000,D4
        MOVE.L #$112233dd,D1
        LEA decoys,A0
        DATALDM (A0)+,D10,#1
        DATALDM (A0)+,D18,#1
        DATALDM (A0)+,D26,#1
        MOVEA.L #$00038000,A3
        MOVEA.L #$00024000,A4
        .word $fef2,$ab3e,$4003  ; raw WIDTH field 26
        LEA result_both_top,A0
        MOVE.L D1,(A0)+
        MOVE.L D3,(A0)+
        DATASTM D11,#0,(A0)+
        DATASTM D19,#0,(A0)+
        DATASTM D27,#0,(A0)+
        ; upper_base
        MOVEQ #16,D2
        MOVE.L #$00050000,D3
        MOVE.L #$00030000,D4
        MOVE.L #$112233dd,D1
        LEA decoys,A0
        DATALDM (A0)+,D10,#1
        DATALDM (A0)+,D18,#1
        DATALDM (A0)+,D26,#1
        MOVEA.L #$00038000,A3
        MOVEA.L #$00024000,A4
        TEX (A10,A3,A4*D2),D1
        LEA result_upper_base,A0
        MOVE.L D1,(A0)+
        MOVE.L D3,(A0)+
        DATASTM D11,#0,(A0)+
        DATASTM D19,#0,(A0)+
        DATASTM D27,#0,(A0)+
        ; upper_all_high
        MOVEQ #16,D2
        MOVE.L #$00050000,D3
        MOVE.L #$00030000,D4
        MOVE.L #$112233dd,D1
        LEA decoys,A0
        DATALDM (A0)+,D10,#1
        DATALDM (A0)+,D18,#1
        DATALDM (A0)+,D26,#1
        MOVEA.L #$00038000,A3
        MOVEA.L #$00024000,A4
        .word $fff2,$233e,$4003  ; raw WIDTH field 18
        LEA result_upper_all_high,A0
        MOVE.L D1,(A0)+
        MOVE.L D3,(A0)+
        DATASTM D11,#0,(A0)+
        DATASTM D19,#0,(A0)+
        DATASTM D27,#0,(A0)+
        LEA saved,A0
        .LoadD1Aliases A0
        DATALDM (A0)+,D10,#1
        DATALDM (A0)+,D18,#1
        DATALDM (A0)+,D26,#1
        LEA 0(A5),A10
        .RestoreUpperXY
        ; Capture raw diagnostic data. No CPU pass/fail assertion is made.
        LEA dos_name,A1
        MOVEQ #36,D0
        MOVEA.L SysBase.W,A6
        JSR OpenLibrary(A6)
        TST.L D0
        BEQ no_dos
        MOVEA.L D0,A6
        LEA output_name,A0
        MOVE.L A0,D1
        MOVE.L #1006,D2
        JSR -30(A6)
        TST.L D0
        BEQ capture_failed
        MOVE.L D0,D4
        MOVE.L D4,D1
        LEA results,A0
        MOVE.L A0,D2
        MOVE.L #200,D3
        JSR -48(A6)
        MOVEQ #0,D5
        CMPI.L #200,D0
        BEQ close_file
        MOVEQ #20,D5
close_file:
        MOVE.L D4,D1
        JSR -36(A6)
        TST.L D0
        BNE check_write
        MOVEQ #20,D5
check_write:
        TST.L D5
        BNE capture_failed
        LEA observed_msg,A0
        MOVE.L A0,D1
        JSR PutStr(A6)
        MOVEQ #0,D5
        BRA close_dos
capture_failed:
        MOVEQ #20,D5
close_dos:
        MOVEA.L A6,A1
        MOVEA.L SysBase.W,A6
        JSR CloseLibrary(A6)
        BRA exit
no_dos:
        MOVEQ #20,D5
exit:
        MOVE.L D5,D0
        MOVEM.L (SP)+,D2-D7/A2-A6
        RTS
dos_name:
        .byte "dos.library",0
output_name:
        .byte "output.bin",0
observed_msg:
        .byte "OBS texture_diagnostic",10,0
        .align 4
d1_aliases:
        .long $192a3b4c,$40516273,$748596a7
saved:
        .long 0,0,0
        .long 0,0,0,0,0,0
decoys:
        .long 13,$a1b2c3ad,7,$aabbccee,9,$d1e2f3fd
results:
result_low_integer:
        .long 0,0,0,0,0
result_low_fractional:
        .long 0,0,0,0,0
result_middle_stride:
        .long 0,0,0,0,0
result_high_stride:
        .long 0,0,0,0,0
result_middle_destination:
        .long 0,0,0,0,0
result_high_destination:
        .long 0,0,0,0,0
result_both_high:
        .long 0,0,0,0,0
result_both_top:
        .long 0,0,0,0,0
result_upper_base:
        .long 0,0,0,0,0
result_upper_all_high:
        .long 0,0,0,0,0
texture:
        .byte $40,$41,$42,$43,$44,$45,$46,$47,$48,$49,$4a,$4b,$4c,$4d,$4e,$4f
        .byte $50,$51,$52,$53,$54,$55,$56,$57,$58,$59,$5a,$5b,$5c,$5d,$5e,$5f
        .byte $60,$61,$62,$63,$64,$65,$66,$67,$68,$69,$6a,$6b,$6c,$6d,$6e,$6f
        .byte $70,$71,$72,$73,$74,$75,$76,$77,$78,$79,$7a,$7b,$7c,$7d,$7e,$7f
texture_upper:
        .byte $80,$81,$82,$83,$84,$85,$86,$87,$88,$89,$8a,$8b,$8c,$8d,$8e,$8f
        .byte $90,$91,$92,$93,$94,$95,$96,$97,$98,$99,$9a,$9b,$9c,$9d,$9e,$9f
        .byte $a0,$a1,$a2,$a3,$a4,$a5,$a6,$a7,$a8,$a9,$aa,$ab,$ac,$ad,$ae,$af
        .byte $b0,$b1,$b2,$b3,$b4,$b5,$b6,$b7,$b8,$b9,$ba,$bb,$bc,$bd,$be,$bf
        .endsection
        .place code in ram
        .output "build/texture_diagnostic.hunk", format=hunk, sections=code
.endmodule
