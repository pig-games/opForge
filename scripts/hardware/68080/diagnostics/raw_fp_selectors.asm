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
        ; Read-only EA sweep. Never issue a direct FPU write to An or SP.
        LEA saved,A0
        DATASTM D0,#31,(A0)
        LEA saved_fp,A0
        FSTORE.D FP20,(A0)
        LEA seeds,A0
        DATALDM (A0),D0,#31
        LEA data_regs,A0
        DATASTM D0,#31,(A0)
        ; Keep every An fixed across the sweep, including the output base.
        LEA addr_regs,A0
        LEA 4(A0),A1
        LEA 8(A0),A2
        LEA 12(A0),A3
        LEA 16(A0),A4
        LEA 20(A0),A5
        LEA 24(A0),A6
        MOVE.L A0,0(A0)
        MOVE.L A1,4(A0)
        MOVE.L A2,8(A0)
        MOVE.L A3,12(A0)
        MOVE.L A4,16(A0)
        MOVE.L A5,20(A0)
        MOVE.L A6,24(A0)
        MOVE.L SP,28(A0)
        ; FLOAD.L to FP20 with A=0 then A=1, modes 000 and 001.
        ; Use d16 stores so even the A0 sample sees the recorded pointer.
        .for n in 0..=15
        .word $fc80+n,$4001
        FSTORE.D FP20,32+8*n(A0)
        .endfor
        .for n in 0..=15
        .word $fd80+n,$4001
        FSTORE.D FP20,160+8*n(A0)
        .endfor
        LEA saved_fp,A0
        FLOAD.D (A0),FP20
        LEA saved,A0
        DATALDM (A0),D0,#31
        .include "capture.i"
observed_msg:
        .byte "OBS raw_fp_selectors",10,0
        .align 4
saved:
        .for 32
        .long 0
        .endfor
saved_fp:
        .long 0,0
seeds:
        .for n in 0..=31
        .long 1000+n
        .endfor
results:
        .long $a5a5a5a5
data_regs:
        .for 32
        .long 0
        .endfor
addr_regs:
        .for 72
        .long 0
        .endfor
        .long $5a5a5a5a
results_end:
        .endsection
        .place code in ram
        .output "build/raw_fp_selectors.hunk", format=hunk, sections=code
.endmodule
