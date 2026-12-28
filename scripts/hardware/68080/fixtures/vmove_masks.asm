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
        MOVEM.L D2-D6/A2/A6,-(SP)
        MOVEQ #0,D4
        ; Hardware-proven split: W2 high nibble is low register bits,
        ; bit 11 is the high bit. An incorrect contiguous decoder would
        ; select D6 for D3, D1 for D16, and D9 for D20.
        ; MOVEX.L would reverse the bytes of these counts.
        LEA saved_counts,A0
        DATASTM D16,#0,(A0)+
        DATASTM D20,#0,(A0)+
        DATASTM D9,#0,(A0)
        LEA counts,A0
        DATALDM (A0)+,D16,#0
        DATALDM (A0)+,D20,#0
        DATALDM (A0),D9,#0
        MOVEQ #2,D6
        ; COUNT=0 writes nothing, but advances both EAs by the full 16 bytes.
        LEA byte_seed,A0
        LEA zero_result,A1
        MOVEQ #0,D3
        MOVEQ #21,D0
        MOVE D0,CCR
        VMOVE16C (A0)+,(A1)+,D3
        MOVE CCR,D1
        ANDI.W #$1f,D1
        CMPI.W #$15,D1
        BNE failed
        LEA byte_seed_end,A2
        CMPA.L A2,A0
        BNE failed
        LEA zero_after,A2
        CMPA.L A2,A1
        BNE failed
        LEA zero_result,A0
        LEA expected_zero,A1
        BSR check16
        ; Count above 15 saturates to 16; both endpoints deliberately odd.
        LEA byte_seed,A0
        LEA full_result,A1
        MOVEQ #2,D1
        VMOVE16C (A0)+,(A1)+,D16
        LEA byte_seed_end,A2
        CMPA.L A2,A0
        BNE failed
        LEA full_after,A2
        CMPA.L A2,A1
        BNE failed
        LEA full_result,A0
        LEA byte_seed,A1
        BSR check16
        ; D20 count = 2. A wrong contiguous decoder selects D9 instead.
        LEA byte_seed,A0
        LEA two_result,A1
        VMOVE16C (A0)+,(A1)+,D20
        LEA byte_seed_end,A2
        CMPA.L A2,A0
        BNE failed
        LEA two_after,A2
        CMPA.L A2,A1
        BNE failed
        LEA two_result,A0
        LEA expected_two,A1
        BSR check16
        ; Byte transparency is positional, not a compacting copy.
        LEA byte_seed,A0
        LEA bm_result,A1
        MOVEQ #5,D3
        VMOVE16C.BM (A0)+,(A1)+,D3
        LEA byte_seed_end,A2
        CMPA.L A2,A0
        BNE failed
        LEA bm_after,A2
        CMPA.L A2,A1
        BNE failed
        LEA bm_result,A0
        LEA expected_bm,A1
        BSR check16
        ; The count is in bytes, transparency compares whole $F81F words.
        LEA word_seed,A0
        LEA wm_result,A1
        MOVEQ #8,D3
        VMOVE16C.WM (A0)+,(A1)+,D3
        LEA word_seed_end,A2
        CMPA.L A2,A0
        BNE failed
        LEA wm_after,A2
        CMPA.L A2,A1
        BNE failed
        LEA wm_result,A0
        LEA expected_wm,A1
        BSR check16
        ; Independent 16-bit mask: bit 15=byte0, bit12=byte3, bit0=byte15.
        LEA byte_seed,A0
        VMOVE16 (A0),V17
        LEA vector_control,A0
        VMOVE16 V17,(A0)
        LEA byte_seed,A1
        BSR check16
        LEA mask_result,A1
        MOVE.L #$9001,D3
        STOREMASK V17,D3,(A1)+
        LEA mask_after,A2
        CMPA.L A2,A1
        BNE failed
        LEA mask_result,A0
        LEA expected_mask,A1
        BSR check16
        ; A scaled source must select the known second half, not ignore
        ; the scale or modify the base register.
        MOVEQ #1,D4
        LEA indexed_seed,A0
        LEA indexed_result,A1
        MOVEQ #4,D3
        VMOVE16 (A0,D3.W*4),(A1)
        LEA indexed_seed,A2
        CMPA.L A2,A0
        BNE failed
        LEA indexed_result,A2
        CMPA.L A2,A1
        BNE failed
        LEA indexed_result,A0
        LEA indexed_expected,A1
        BSR check16
        MOVEQ #0,D2
        LEA pass_msg,A2
        BRA report
; Compare fixed expected bytes and check both canaries.
check16:
        CMPI.B #$a5,-1(A0)
        BNE check_failed
        MOVEQ #3,D1
check_loop:
        CMPM.L (A0)+,(A1)+
        BNE check_failed
        DBRA D1,check_loop
        CMPI.B #$5a,(A0)
        BNE check_failed
        RTS
check_failed:
        ; Remove this subroutine's return address before the common failure path.
        ADDQ.L #4,SP
        BRA failed
failed:
        MOVEQ #10,D2
        LEA fail_msg,A2
        TST.L D4
        BEQ report
        LEA indexed_fail,A2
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
        LEA saved_counts,A0
        DATALDM (A0)+,D16,#0
        DATALDM (A0)+,D20,#0
        DATALDM (A0),D9,#0
        MOVE.L D2,D0
        MOVEM.L (SP)+,D2-D6/A2/A6
        RTS
        .align 4
counts:
        .long 20,2,16
saved_counts:
        .long 0,0,0
        .byte $a5
vector_control:
        .long 0,0,0,0
        .byte $5a
dos_name:
        .byte "dos.library",0
pass_msg:
        .byte "PASS vmove_masks",10,0
indexed_fail:
        .byte "FAIL vmove_masks",10,"stage indexed",10,0
fail_msg:
        .byte "FAIL vmove_masks",10,0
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
        .output "build/vmove_masks.hunk", format=hunk, sections=code
.endmodule
