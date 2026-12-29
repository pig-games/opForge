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
        FSTORE.D FP2,(A0)+
        FSTORE.D FP18,(A0)+
        LEA observed,A1
        ; Each input is exactly representable and within the destination range.
StoreBoth .macro op,src,other
        FLOAD.D (A0)+,.src
        MOVE.L #$a5a55a5a,D1
        .op .src,D1
        MOVE.L D1,(A1)+
        .op .src,(A1)+
        FSTORE.D .src,(A1)+
        FSTORE.D .other,(A1)+
.endmacro
Convert .macro src,other
        LEA values,A0
        FLOAD.D (A0)+,.other
        .for 13
        .StoreBoth FSTORERZ.L,.src,.other
        .endfor
        .for 10
        .StoreBoth FSTOREURZ.L,.src,.other
        .endfor
.endmacro
        .Convert FP18,FP2
        .Convert FP2,FP18
        LEA saved,A0
        FLOAD.D (A0)+,FP2
        FLOAD.D (A0)+,FP18
        .include "capture.i"
observed_msg:
        .byte "OBS fp_round",10,0
        .align 4
saved:
        .long 0,0,0,0
values:
        .long $c0268000,$00000000 ; -11.25
        .long $c1e00000,$00000000 ; -2147483648
        .long $c1dfffff,$fff00000 ; -2147483647.75
        .long $c1700000,$1c000000 ; -16777217.75
        .long $c0effff0,$00000000 ; -65535.5
        .long $bffc0000,$00000000 ; -1.75
        .long $bfe80000,$00000000 ; -0.75
        .long $80000000,$00000000 ; -0.0
        .long $00000000,$00000000 ; 0.0
        .long $3fe80000,$00000000 ; 0.75
        .long $3ffc0000,$00000000 ; 1.75
        .long $41700000,$1c000000 ; 16777217.75
        .long $41dfffff,$ffb00000 ; 2147483646.75
        .long $41dfffff,$ffc00000 ; 2147483647
        .long $00000000,$00000000 ; 0
        .long $3fe80000,$00000000 ; 0.75
        .long $3ffc0000,$00000000 ; 1.75
        .long $40effff0,$00000000 ; 65535.5
        .long $41700000,$1c000000 ; 16777217.75
        .long $41dfffff,$fff00000 ; 2147483647.75
        .long $41e00000,$00000000 ; 2147483648
        .long $41e00000,$00180000 ; 2147483648.75
        .long $41efffff,$ffd80000 ; 4294967294.75
        .long $41efffff,$ffe00000 ; 4294967295
results:
        .long $a5a5a5a5
observed:
        .for 276
        .long $cccccccc
        .endfor
        .long $5a5a5a5a
results_end:
        .endsection
        .place code in ram
        .output "build/fp_round.hunk", format=hunk, sections=code
.endmodule
