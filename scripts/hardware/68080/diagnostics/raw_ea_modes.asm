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
        FSTORE.D FP17,(A0)+
        VSTOREM V2,#0,(A0)
        LEA observed,A5
        ; Each group uses lower indirect then upper indirect, postincrement,
        ; predecrement and a displaced source with indirect destination.
        ; VMOVE16
        MOVEQ #0,D0
        MOVEQ #0,D1
        BSR setup
        .word $0ed2,$5413
        BSR record
        MOVEQ #0,D0
        MOVEQ #0,D1
        BSR setup
        .word $0ed2,$5553
        BSR record
        MOVEQ #0,D0
        MOVEQ #0,D1
        BSR setup
        .word $0eda,$555b
        BSR record
        MOVEQ #16,D0
        MOVEQ #16,D1
        BSR setup
        .word $0ee2,$5563
        BSR record
        MOVEQ #-16,D0
        MOVEQ #0,D1
        BSR setup
        .word $0eea,$5553,$0010
        BSR record
        ; VMOVE8
        MOVEQ #0,D0
        MOVEQ #0,D1
        BSR setup
        .word $0ed2,$4413
        BSR record
        MOVEQ #0,D0
        MOVEQ #0,D1
        BSR setup
        .word $0ed2,$4553
        BSR record
        MOVEQ #0,D0
        MOVEQ #0,D1
        BSR setup
        .word $0eda,$455b
        BSR record
        MOVEQ #8,D0
        MOVEQ #8,D1
        BSR setup
        .word $0ee2,$4563
        BSR record
        MOVEQ #-16,D0
        MOVEQ #0,D1
        BSR setup
        .word $0eea,$4553,$0010
        BSR record
        ; FPU
        MOVEQ #0,D0
        MOVEQ #0,D1
        BSR setup
        .word $fc92,$1041,$fc93,$1042
        BSR record
        MOVEQ #0,D0
        MOVEQ #0,D1
        BSR setup
        .word $fd92,$1041,$fd93,$1042
        BSR record
        MOVEQ #0,D0
        MOVEQ #0,D1
        BSR setup
        .word $fd9a,$1041,$fd9b,$1042
        BSR record
        MOVEQ #8,D0
        MOVEQ #8,D1
        BSR setup
        .word $fda2,$1041,$fda3,$1042
        BSR record
        MOVEQ #-16,D0
        MOVEQ #0,D1
        BSR setup
        .word $fdaa,$1041,$0010,$fd93,$1042
        BSR record
        ; AMMX
        MOVEQ #0,D0
        MOVEQ #0,D1
        BSR setup
        .word $fe12,$2003,$fe13,$2005
        BSR record
        MOVEQ #0,D0
        MOVEQ #0,D1
        BSR setup
        .word $ff12,$2003,$ff13,$2005
        BSR record
        MOVEQ #0,D0
        MOVEQ #0,D1
        BSR setup
        .word $ff1a,$2003,$ff1b,$2005
        BSR record
        MOVEQ #16,D0
        MOVEQ #16,D1
        BSR setup
        .word $ff22,$2003,$ff23,$2005
        BSR record
        MOVEQ #-16,D0
        MOVEQ #0,D1
        BSR setup
        .word $ff2a,$2003,$0010,$ff13,$2005
        BSR record
        LEA saved,A0
        ADDRLDM (A0)+,A10,#1
        FLOAD.D (A0)+,FP17
        VLOADM (A0),V2,#0
        BRA capture
setup:
        LEA outputs,A0
        MOVEQ #19,D2
fill:
        MOVE.L #$cccccccc,(A0)+
        DBRA D2,fill
        LEA high_input,A0
        ADDA.L D0,A0
        LEA 0(A0),A10
        LEA low_input,A2
        ADDA.L D0,A2
        LEA high_out,A0
        ADDA.L D1,A0
        LEA 0(A0),A11
        LEA low_out,A3
        ADDA.L D1,A3
        LEA before,A0
        ADDRSTM A2,#1,(A0)+
        ADDRSTM A10,#1,(A0)
        RTS
record:
        LEA after,A0
        ADDRSTM A2,#1,(A0)+
        ADDRSTM A10,#1,(A0)
        LEA before,A0
        MOVE.L 8(A0),D0
        SUB.L (A0),D0
        MOVE.L D0,(A5)+
        MOVE.L 12(A0),D0
        SUB.L 4(A0),D0
        MOVE.L D0,(A5)+
        MOVEQ #3,D1
delta:
        MOVE.L 16(A0),D0
        SUB.L (A0)+,D0
        MOVE.L D0,(A5)+
        DBRA D1,delta
        LEA outputs,A0
        MOVEQ #19,D1
copy:
        MOVE.L (A0)+,(A5)+
        DBRA D1,copy
        RTS
capture:
        .include "capture.i"
observed_msg:
        .byte "OBS raw_ea_modes",10,0
        .align 4
saved:
        .for 8
        .long 0
        .endfor
before:
        .long 0,0,0,0
after:
        .long 0,0,0,0
        .long $aaaa0000,0,0,0
low_input:
        .long $bff00000,0,$11112222,$33334444
        .long $bbbb0000,0,0,0
high_input:
        .long $400921fb,$54442d18,$aaaa5555,$5a5a1234
        .long $dddd0000,0,0,0
outputs:
        .long 0,0,0,0
low_out:
        .long 0,0,0,0
        .long 0,0,0,0
high_out:
        .long 0,0,0,0
        .long 0,0,0,0
results:
        .long $a5a5a5a5
observed:
        .for 520
        .long 0
        .endfor
        .long $5a5a5a5a
results_end:
        .endsection
        .place code in ram
        .output "build/raw_ea_modes.hunk", format=hunk, sections=code
.endmodule
