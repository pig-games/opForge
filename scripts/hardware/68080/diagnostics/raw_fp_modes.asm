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
        LEA saved,A0
        ADDRSTM A10,#1,(A0)+
        FSTOREM.D FP0,#2,(A0)+
        FSTOREM.D FP16,#2,(A0)
        LEA zero,A0
        FLOAD.D (A0),FP0
        FLOAD.D (A0),FP16
        LEA observed,A5
        ; Each group has a low EA baseline, then upper EAs with low
        ; and high FP registers. Keep both possible pointer pairs valid.
        ; L
        BSR setup
        .word $fc1a,$1001,$fc1b,$1002
        BSR record
        BSR setup
        .word $fd1a,$1001,$fd1b,$1002
        BSR record
        BSR setup
        .word $fd9a,$1001,$fd9b,$1002
        BSR record
        ; S
        BSR setup
        .word $fc1a,$1021,$fc1b,$1022
        BSR record
        BSR setup
        .word $fd1a,$1021,$fd1b,$1022
        BSR record
        BSR setup
        .word $fd9a,$1021,$fd9b,$1022
        BSR record
        ; D
        BSR setup
        .word $fc1a,$1041,$fc1b,$1042
        BSR record
        BSR setup
        .word $fd1a,$1041,$fd1b,$1042
        BSR record
        BSR setup
        .word $fd9a,$1041,$fd9b,$1042
        BSR record
        ; ADD
        BSR setup
        .word $fc1a,$0248,$fc1b,$2042
        BSR record
        BSR setup
        .word $fd1a,$0248,$fd1b,$2042
        BSR record
        BSR setup
        .word $fdda,$0248,$fd9b,$2042
        BSR record
        ; MULTIPLE
        BSR setup
        .word $fc1a,$1145,$fc1b,$1146
        BSR record
        BSR setup
        .word $fd1a,$1145,$fd1b,$1146
        BSR record
        BSR setup
        .word $fd9a,$1145,$fd9b,$1146
        BSR record
        LEA saved,A0
        ADDRLDM (A0)+,A10,#1
        FLOADM.D (A0)+,FP0,#2
        FLOADM.D (A0),FP16,#2
        BRA capture
setup:
        LEA high_input,A0
        LEA 0(A0),A10
        LEA low_input,A2
        LEA 28(A5),A3
        LEA 48(A5),A11
        RTS
record:
        ; Record the four pointers with scalar instructions, separate
        ; from both the FPU and the AMMX multiple-register unit.
        LEA (A10),A0
        LEA (A11),A1
        LEA low_input,A4
        SUBA.L A4,A2
        LEA high_input,A4
        SUBA.L A4,A0
        SUBA.L A5,A3
        SUBA.L A5,A1
        MOVE.L A2,(A5)+
        MOVE.L A3,(A5)+
        MOVE.L A0,(A5)+
        MOVE.L A1,(A5)+
        LEA 52(A5),A5
        RTS
capture:
        .include "capture.i"
observed_msg:
        .byte "OBS raw_fp_modes",10,0
        .align 4
saved:
        .for 14
        .long 0
        .endfor
zero:
        .long 0,0
low_input:
        .long $bff00000,0,$40000000,0
high_input:
        .long $40100000,0,$40200000,0
results:
        .long $a5a5a5a5
observed:
        .for 15
        .long 0,0,0,0
        .long $aaaaaaaa,$bbbbbbbb,$dddddddd
        .long $cccccccc,$cccccccc,$cccccccc,$cccccccc
        .long $eeeeeeee
        .long $cccccccc,$cccccccc,$cccccccc,$cccccccc
        .long $ffffffff
        .endfor
        .long $5a5a5a5a
results_end:
        .endsection
        .place code in ram
        .output "build/raw_fp_modes.hunk", format=hunk, sections=code
.endmodule
