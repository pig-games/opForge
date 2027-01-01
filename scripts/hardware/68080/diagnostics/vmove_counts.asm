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
        ; Two observations uniquely identify each selector even with saturation.
        LEA saved,A0
        DATASTM D0,#31,(A0)
        LEA observed,A1
        LEA ascending,A0
        DATALDM (A0),D0,#31
        LEA input,A0
        VMOVE16C (A0),(A1)+,D0
        VMOVE16C (A0),(A1)+,D1
        VMOVE16C (A0),(A1)+,D2
        VMOVE16C (A0),(A1)+,D3
        VMOVE16C (A0),(A1)+,D4
        VMOVE16C (A0),(A1)+,D5
        VMOVE16C (A0),(A1)+,D6
        VMOVE16C (A0),(A1)+,D7
        VMOVE16C (A0),(A1)+,D8
        VMOVE16C (A0),(A1)+,D9
        VMOVE16C (A0),(A1)+,D10
        VMOVE16C (A0),(A1)+,D11
        VMOVE16C (A0),(A1)+,D12
        VMOVE16C (A0),(A1)+,D13
        VMOVE16C (A0),(A1)+,D14
        VMOVE16C (A0),(A1)+,D15
        VMOVE16C (A0),(A1)+,D16
        VMOVE16C (A0),(A1)+,D17
        VMOVE16C (A0),(A1)+,D18
        VMOVE16C (A0),(A1)+,D19
        VMOVE16C (A0),(A1)+,D20
        VMOVE16C (A0),(A1)+,D21
        VMOVE16C (A0),(A1)+,D22
        VMOVE16C (A0),(A1)+,D23
        VMOVE16C (A0),(A1)+,D24
        VMOVE16C (A0),(A1)+,D25
        VMOVE16C (A0),(A1)+,D26
        VMOVE16C (A0),(A1)+,D27
        VMOVE16C (A0),(A1)+,D28
        VMOVE16C (A0),(A1)+,D29
        VMOVE16C (A0),(A1)+,D30
        VMOVE16C (A0),(A1)+,D31
        LEA pointers,A2
        MOVE.L A1,(A2)+
        LEA descending,A0
        DATALDM (A0),D0,#31
        LEA input,A0
        VMOVE16C (A0),(A1)+,D0
        VMOVE16C (A0),(A1)+,D1
        VMOVE16C (A0),(A1)+,D2
        VMOVE16C (A0),(A1)+,D3
        VMOVE16C (A0),(A1)+,D4
        VMOVE16C (A0),(A1)+,D5
        VMOVE16C (A0),(A1)+,D6
        VMOVE16C (A0),(A1)+,D7
        VMOVE16C (A0),(A1)+,D8
        VMOVE16C (A0),(A1)+,D9
        VMOVE16C (A0),(A1)+,D10
        VMOVE16C (A0),(A1)+,D11
        VMOVE16C (A0),(A1)+,D12
        VMOVE16C (A0),(A1)+,D13
        VMOVE16C (A0),(A1)+,D14
        VMOVE16C (A0),(A1)+,D15
        VMOVE16C (A0),(A1)+,D16
        VMOVE16C (A0),(A1)+,D17
        VMOVE16C (A0),(A1)+,D18
        VMOVE16C (A0),(A1)+,D19
        VMOVE16C (A0),(A1)+,D20
        VMOVE16C (A0),(A1)+,D21
        VMOVE16C (A0),(A1)+,D22
        VMOVE16C (A0),(A1)+,D23
        VMOVE16C (A0),(A1)+,D24
        VMOVE16C (A0),(A1)+,D25
        VMOVE16C (A0),(A1)+,D26
        VMOVE16C (A0),(A1)+,D27
        VMOVE16C (A0),(A1)+,D28
        VMOVE16C (A0),(A1)+,D29
        VMOVE16C (A0),(A1)+,D30
        VMOVE16C (A0),(A1)+,D31
        MOVE.L A1,(A2)+
        LEA saved,A0
        DATALDM (A0),D0,#31
        .include "capture.i"
observed_msg:
        .byte "OBS vmove_counts",10,0
        .align 4
saved:
        .for 32
        .long 0
        .endfor
ascending:
        .long 0,1,2,3,4,5,6,7,8,9,10,11,12,13,14,15
        .long 16,17,18,19,20,21,22,23,24,25,26,27,28,29,30,31
descending:
        .long 31,30,29,28,27,26,25,24,23,22,21,20,19,18,17,16
        .long 15,14,13,12,11,10,9,8,7,6,5,4,3,2,1,0
input:
        .long $01020304,$05060708,$090a0b0c,$0d0e0f10
results:
pointers:
        .long 0,0,$a5a5a5a5
observed:
        .for 256
        .long $cccccccc
        .endfor
        .long $5a5a5a5a
results_end:
        .endsection
        .place code in ram
        .output "build/vmove_counts.hunk", format=hunk, sections=code
.endmodule
