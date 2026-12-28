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
        LEA b_seed,A0
        VMOVE16 (A0),V17
        LEA a_seed,A0
        MERGEB (A0),V17,V30
        LEA merge_b_result,A0
        VSTOREM V30,#1,(A0)+
        LEA merge_b_after,A1
        CMPA.L A1,A0
        BNE failed
        LEA merge_b_result,A0
        LEA expected_merge_b,A1
        MOVEQ #7,D0
        BSR check_words
        LEA a_seed,A0
        MERGEW (A0),V17,V30
        LEA merge_w_result,A0
        VSTOREM V30,#1,(A0)+
        LEA merge_w_after,A1
        CMPA.L A1,A0
        BNE failed
        LEA merge_w_result,A0
        LEA expected_merge_w,A1
        MOVEQ #7,D0
        BSR check_words
        LEA a_seed,A0
        MERGEL (A0),V17,V30
        LEA merge_l_result,A0
        VSTOREM V30,#1,(A0)+
        LEA merge_l_after,A1
        CMPA.L A1,A0
        BNE failed
        LEA merge_l_result,A0
        LEA expected_merge_l,A1
        MOVEQ #7,D0
        BSR check_words
        ; Supply a zero B field for the unary conversion.
        LEA a_seed,A0
        UNPACKBUSW (A0),V0,V30
        LEA unpack_result,A0
        VSTOREM V30,#1,(A0)+
        LEA unpack_after,A1
        CMPA.L A1,A0
        BNE failed
        LEA unpack_result,A0
        LEA expected_unpack,A1
        MOVEQ #7,D0
        BSR check_words
        ; Separately seeded signed words: clipping, d-before-b lane order.
        LEA pack_b,A0
        VMOVE16 (A0),V17
        LEA pack_d,A0
        VMOVE16 (A0),V30
        LEA pack_result,A0
        PACKUSWB V17,V30,(A0)+
        LEA pack_after,A1
        CMPA.L A1,A0
        BNE failed
        LEA pack_result,A0
        LEA expected_pack,A1
        MOVEQ #3,D0
        BSR check_words
        MOVEQ #0,D2
        LEA pass_msg,A2
        BRA report
check_words:
        CMPI.L #$a5a55a5a,-4(A0)
        BNE check_failed
check_loop:
        CMPM.L (A0)+,(A1)+
        BNE check_failed
        DBRA D0,check_loop
        CMPI.L #$5a5aa5a5,(A0)
        BNE check_failed
        RTS
check_failed:
        ADDQ.L #4,SP
        BRA failed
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
        .byte "PASS vector_pair_lanes",10,0
fail_msg:
        .byte "FAIL vector_pair_lanes",10,0
        .align 4
a_seed:
        .long $a0a1a2a3,$a4a5a6a7,$a8a9aaab,$acadaeaf
b_seed:
        .long $10111213,$14151617,$18191a1b,$1c1d1e1f
expected_merge_b:
        .long $10a011a1,$12a213a3,$14a415a5,$16a617a7
        .long $18a819a9,$1aaa1bab,$1cac1dad,$1eae1faf
expected_merge_w:
        .long $1011a0a1,$1213a2a3,$1415a4a5,$1617a6a7
        .long $1819a8a9,$1a1baaab,$1c1dacad,$1e1faeaf
expected_merge_l:
        .long $10111213,$a0a1a2a3,$14151617,$a4a5a6a7
        .long $18191a1b,$a8a9aaab,$1c1d1e1f,$acadaeaf
expected_unpack:
        .long $00a000a1,$00a200a3,$00a400a5,$00a600a7
        .long $00a800a9,$00aa00ab,$00ac00ad,$00ae00af
pack_d:
        .word $ffff,0,1,$007f,$0080,$00ff,$0100,$7fff
pack_b:
        .word $8000,$ff80,2,$0033,$00aa,$00fe,$0101,$0022
expected_pack:
        .long $0000017f,$80ffffff,$00000233,$aafeff22
        .long $a5a55a5a
merge_b_result:
        .long 0,0,0,0,0,0,0,0
merge_b_after:
        .long $5a5aa5a5
        .long $a5a55a5a
merge_w_result:
        .long 0,0,0,0,0,0,0,0
merge_w_after:
        .long $5a5aa5a5
        .long $a5a55a5a
merge_l_result:
        .long 0,0,0,0,0,0,0,0
merge_l_after:
        .long $5a5aa5a5
        .long $a5a55a5a
unpack_result:
        .long 0,0,0,0,0,0,0,0
unpack_after:
        .long $5a5aa5a5
        .long $a5a55a5a
pack_result:
        .long 0,0,0,0
pack_after:
        .long $5a5aa5a5
        .endsection
        .place code in ram
        .output "build/vector_pair_lanes.hunk", format=hunk, sections=code
.endmodule
