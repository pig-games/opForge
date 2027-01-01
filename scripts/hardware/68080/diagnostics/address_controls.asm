.module main
; Core 13020 diagnostic. Return observations without asserting a CPU pass.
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
        LEA (A8),A4
        LEA (A9),A5
        LEA saved,A0
        FSTORE.D FP17,(A0)
        LEA deltas,A3
        LEA v_upper,A0
        LEA 0(A0),A8
        LEA v_lower,A0
        LEA upper_out,A1
        LEA 0(A1),A9
        LEA lower_out,A1
        VMOVE16 (A8)+,(A9)+
        BSR pointers
        LEA f_upper,A0
        LEA 0(A0),A8
        LEA f_lower,A0
        LEA upper_fp,A1
        LEA 0(A1),A9
        LEA lower_fp,A1
        FLOAD.D (A8)+,FP17
        FSTORE.D FP17,(A9)+
        BSR pointers
        LEA fp_control,A0
        FSTORE.D FP17,(A0)
        LEA saved,A0
        FLOAD.D (A0),FP17
        LEA 0(A4),A8
        LEA 0(A5),A9
        BRA capture
pointers:
        ; Record actual A0, A1, A8 and A9 relative to fixed known starts.
        MOVE.L A0,D0
        MOVE.L A1,D1
        LEA (A8),A2
        MOVE.L A2,D2
        LEA (A9),A2
        MOVE.L A2,D3
        LEA v_lower,A2
        MOVE.L A2,D4
        SUB.L D4,D0
        SUB.L D4,D1
        SUB.L D4,D2
        SUB.L D4,D3
        MOVE.L D0,(A3)+
        MOVE.L D1,(A3)+
        MOVE.L D2,(A3)+
        MOVE.L D3,(A3)+
        RTS
capture:
        .include "capture.i"
observed_msg:
        .byte "OBS address_controls",10,0
        .align 4
saved:
        .long 0,0
v_lower:
        .long $11111111,$22222222,$33333333,$44444444
v_upper:
        .long $01234567,$89abcdef,$fedcba98,$76543210
f_lower:
        .long $bff00000,0
f_upper:
        .long $400921fb,$54442d18
results:
deltas:
        .long 0,0,0,0
        .long 0,0,0,0
lower_out:
        .long $aaaaaaaa,$aaaaaaaa,$aaaaaaaa,$aaaaaaaa,$c0decafe
upper_out:
        .long $bbbbbbbb,$bbbbbbbb,$bbbbbbbb,$bbbbbbbb,$12345678
lower_fp:
        .long $cccccccc,$cccccccc,$5a5a5a5a
upper_fp:
        .long $dddddddd,$dddddddd,$a5a5a5a5
fp_control:
        .long 0,0
results_end:
        .endsection
        .place code in ram
        .output "build/address_controls.hunk", format=hunk, sections=code
.endmodule
