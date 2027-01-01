.module main
; Diagnostic: retain each result, pointer delta, CCR and canaries.
        .cpu 68080
        .fpu 68080
        .region ram, $0000, $ffff
        .section code, kind=code
SysBase = 4
OpenLibrary = -552
CloseLibrary = -414
PutStr = -948
start:
        MOVEM.L D2-D7/A2-A6,-(SP)
        LEA saved_data,A0
        DATASTM D9,#0,(A0)+
        DATASTM D16,#0,(A0)+
        DATASTM D20,#0,(A0)+
        LEA saved_vector,A0
        VSTOREM V17,#0,(A0)
        MOVEQ #2,D6
        MOVEQ #20,D0
        MOVEX.L D0,D16
        ; zero
        LEA byte_seed,A0
        LEA zero_result,A1
        MOVEQ #0,D3
        MOVEQ #21,D0
        MOVE D0,CCR
        VMOVE16C (A0)+,(A1)+,D3
        MOVE CCR,D1
        ANDI.L #$1f,D1
        LEA observation_zero,A3
        MOVE.L D1,(A3)+
        MOVE.L A0,D0
        LEA byte_seed,A2
        MOVE.L A2,D2
        SUB.L D2,D0
        MOVE.L D0,(A3)+
        MOVE.L A1,D0
        LEA zero_result,A2
        MOVE.L A2,D2
        SUB.L D2,D0
        MOVE.L D0,(A3)+
        MOVEQ #0,D0
        MOVE.B -1(A2),D0
        MOVE.L D0,(A3)+
        MOVE.L (A2)+,(A3)+
        MOVE.L (A2)+,(A3)+
        MOVE.L (A2)+,(A3)+
        MOVE.L (A2)+,(A3)+
        MOVEQ #0,D0
        MOVE.B (A2),D0
        MOVE.L D0,(A3)+
        ; saturated
        LEA byte_seed,A0
        LEA full_result,A1
        MOVEQ #2,D1
        VMOVE16C (A0)+,(A1)+,D16
        MOVE CCR,D1
        ANDI.L #$1f,D1
        LEA observation_saturated,A3
        MOVE.L D1,(A3)+
        MOVE.L A0,D0
        LEA byte_seed,A2
        MOVE.L A2,D2
        SUB.L D2,D0
        MOVE.L D0,(A3)+
        MOVE.L A1,D0
        LEA full_result,A2
        MOVE.L A2,D2
        SUB.L D2,D0
        MOVE.L D0,(A3)+
        MOVEQ #0,D0
        MOVE.B -1(A2),D0
        MOVE.L D0,(A3)+
        MOVE.L (A2)+,(A3)+
        MOVE.L (A2)+,(A3)+
        MOVE.L (A2)+,(A3)+
        MOVE.L (A2)+,(A3)+
        MOVEQ #0,D0
        MOVE.B (A2),D0
        MOVE.L D0,(A3)+
        ; high_two
        LEA byte_seed,A0
        LEA two_result,A1
        MOVEQ #2,D0
        MOVEX.L D0,D20
        MOVEQ #16,D0
        MOVEX.L D0,D9
        VMOVE16C (A0)+,(A1)+,D20
        MOVE CCR,D1
        ANDI.L #$1f,D1
        LEA observation_high_two,A3
        MOVE.L D1,(A3)+
        MOVE.L A0,D0
        LEA byte_seed,A2
        MOVE.L A2,D2
        SUB.L D2,D0
        MOVE.L D0,(A3)+
        MOVE.L A1,D0
        LEA two_result,A2
        MOVE.L A2,D2
        SUB.L D2,D0
        MOVE.L D0,(A3)+
        MOVEQ #0,D0
        MOVE.B -1(A2),D0
        MOVE.L D0,(A3)+
        MOVE.L (A2)+,(A3)+
        MOVE.L (A2)+,(A3)+
        MOVE.L (A2)+,(A3)+
        MOVE.L (A2)+,(A3)+
        MOVEQ #0,D0
        MOVE.B (A2),D0
        MOVE.L D0,(A3)+
        ; byte_mask
        LEA byte_seed,A0
        LEA bm_result,A1
        MOVEQ #5,D3
        VMOVE16C.BM (A0)+,(A1)+,D3
        MOVE CCR,D1
        ANDI.L #$1f,D1
        LEA observation_byte_mask,A3
        MOVE.L D1,(A3)+
        MOVE.L A0,D0
        LEA byte_seed,A2
        MOVE.L A2,D2
        SUB.L D2,D0
        MOVE.L D0,(A3)+
        MOVE.L A1,D0
        LEA bm_result,A2
        MOVE.L A2,D2
        SUB.L D2,D0
        MOVE.L D0,(A3)+
        MOVEQ #0,D0
        MOVE.B -1(A2),D0
        MOVE.L D0,(A3)+
        MOVE.L (A2)+,(A3)+
        MOVE.L (A2)+,(A3)+
        MOVE.L (A2)+,(A3)+
        MOVE.L (A2)+,(A3)+
        MOVEQ #0,D0
        MOVE.B (A2),D0
        MOVE.L D0,(A3)+
        ; word_mask
        LEA word_seed,A0
        LEA wm_result,A1
        MOVEQ #8,D3
        VMOVE16C.WM (A0)+,(A1)+,D3
        MOVE CCR,D1
        ANDI.L #$1f,D1
        LEA observation_word_mask,A3
        MOVE.L D1,(A3)+
        MOVE.L A0,D0
        LEA word_seed,A2
        MOVE.L A2,D2
        SUB.L D2,D0
        MOVE.L D0,(A3)+
        MOVE.L A1,D0
        LEA wm_result,A2
        MOVE.L A2,D2
        SUB.L D2,D0
        MOVE.L D0,(A3)+
        MOVEQ #0,D0
        MOVE.B -1(A2),D0
        MOVE.L D0,(A3)+
        MOVE.L (A2)+,(A3)+
        MOVE.L (A2)+,(A3)+
        MOVE.L (A2)+,(A3)+
        MOVE.L (A2)+,(A3)+
        MOVEQ #0,D0
        MOVE.B (A2),D0
        MOVE.L D0,(A3)+
        ; store_mask
        LEA byte_seed,A0
        LEA mask_result,A1
        VMOVE16 (A0),V17
        MOVE.L #$9001,D3
        STOREMASK V17,D3,(A1)+
        MOVE CCR,D1
        ANDI.L #$1f,D1
        LEA observation_store_mask,A3
        MOVE.L D1,(A3)+
        MOVE.L A0,D0
        LEA byte_seed,A2
        MOVE.L A2,D2
        SUB.L D2,D0
        MOVE.L D0,(A3)+
        MOVE.L A1,D0
        LEA mask_result,A2
        MOVE.L A2,D2
        SUB.L D2,D0
        MOVE.L D0,(A3)+
        MOVEQ #0,D0
        MOVE.B -1(A2),D0
        MOVE.L D0,(A3)+
        MOVE.L (A2)+,(A3)+
        MOVE.L (A2)+,(A3)+
        MOVE.L (A2)+,(A3)+
        MOVE.L (A2)+,(A3)+
        MOVEQ #0,D0
        MOVE.B (A2),D0
        MOVE.L D0,(A3)+
        ; Scaled LEA followed by a supported indirect VMOVE16.
        LEA indexed_seed,A0
        LEA indexed_result,A1
        MOVEQ #4,D3
        LEA 0(A0,D3.W*4),A2
        VMOVE16 (A2),(A1)
        MOVE CCR,D1
        ANDI.L #$1f,D1
        LEA observation_indexed,A3
        MOVE.L D1,(A3)+
        MOVE.L A0,D0
        LEA indexed_seed,A2
        MOVE.L A2,D2
        SUB.L D2,D0
        MOVE.L D0,(A3)+
        MOVE.L A1,D0
        LEA indexed_result,A2
        MOVE.L A2,D2
        SUB.L D2,D0
        MOVE.L D0,(A3)+
        MOVEQ #0,D0
        MOVE.B -1(A2),D0
        MOVE.L D0,(A3)+
        MOVE.L (A2)+,(A3)+
        MOVE.L (A2)+,(A3)+
        MOVE.L (A2)+,(A3)+
        MOVE.L (A2)+,(A3)+
        MOVEQ #0,D0
        MOVE.B (A2),D0
        MOVE.L D0,(A3)+
        LEA saved_data,A0
        DATALDM (A0)+,D9,#0
        DATALDM (A0)+,D16,#0
        DATALDM (A0)+,D20,#0
        LEA saved_vector,A0
        VLOADM (A0),V17,#0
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
        MOVE.L #252,D3
        JSR -48(A6)
        MOVEQ #0,D5
        CMPI.L #252,D0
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
        .byte "OBS vmove_diagnostic",10,0
        .align 4
saved_data:
        .long 0,0,0
saved_vector:
        .long 0,0,0,0
results:
observation_zero:
        .long 0,0,0,0,0,0,0,0,0
observation_saturated:
        .long 0,0,0,0,0,0,0,0,0
observation_high_two:
        .long 0,0,0,0,0,0,0,0,0
observation_byte_mask:
        .long 0,0,0,0,0,0,0,0,0
observation_word_mask:
        .long 0,0,0,0,0,0,0,0,0
observation_store_mask:
        .long 0,0,0,0,0,0,0,0,0
observation_indexed:
        .long 0,0,0,0,0,0,0,0,0
        .align 2
        .byte 0
byte_seed:
        .long $11002200,$33445566,$778899aa,$bbccddee
byte_seed_end:
        .align 2
        .byte 0
word_seed:
        .long $1234f81f,$abcd5678,$f81f9abc,$def01357
word_seed_end:
expected_zero:
        .long $cccccccc,$cccccccc,$cccccccc,$cccccccc
expected_two:
        .long $1100cccc,$cccccccc,$cccccccc,$cccccccc
expected_bm:
        .long $11cc22cc,$33cccccc,$cccccccc,$cccccccc
expected_wm:
        .long $1234cccc,$abcd5678,$cccccccc,$cccccccc
expected_mask:
        .long $11cccc00,$cccccccc,$cccccccc,$ccccccee
        .align 2
        .byte $a5
zero_result:
        .long $cccccccc,$cccccccc,$cccccccc,$cccccccc
zero_after:
        .byte $5a
        .align 2
        .byte $a5
full_result:
        .long $cccccccc,$cccccccc,$cccccccc,$cccccccc
full_after:
        .byte $5a
        .align 2
        .byte $a5
two_result:
        .long $cccccccc,$cccccccc,$cccccccc,$cccccccc
two_after:
        .byte $5a
        .align 2
        .byte $a5
bm_result:
        .long $cccccccc,$cccccccc,$cccccccc,$cccccccc
bm_after:
        .byte $5a
        .align 2
        .byte $a5
wm_result:
        .long $cccccccc,$cccccccc,$cccccccc,$cccccccc
wm_after:
        .byte $5a
        .align 2
        .byte $a5
mask_result:
        .long $cccccccc,$cccccccc,$cccccccc,$cccccccc
mask_after:
        .byte $5a
        .align 2
indexed_seed:
        .long $11223344,$55667788,$99aabbcc,$ddeeff00
indexed_expected:
        .long $9f8e7d6c,$5b4a3928,$1706f5e4,$d3c2b1a0
        .byte $a5
indexed_result:
        .long 0,0,0,0
        .byte $5a
        .endsection
        .place code in ram
        .output "build/vmove_diagnostic.hunk", format=hunk, sections=code
.endmodule
