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
        .include "bank_pairs.i"
Edges .macro op
        .TestBanks .op,D7,D8
        .TestBanks .op,D15,D16
        .TestBanks .op,D23,D24
        .TestBanks .op,D31,D0
.endmacro
        .AllPairs MOVE.L
        .AllPairs ADD.L
        .AllPairs SUB.L
        .AllPairs CMP.L
        .AllPairs AND.L
        .AllPairs OR.L
        .Edges MOVE.B
        .Edges ADD.B
        .Edges SUB.B
        .Edges CMP.B
        .Edges AND.B
        .Edges OR.B
        .Edges MOVE.W
        .Edges ADD.W
        .Edges SUB.W
        .Edges CMP.W
        .Edges AND.W
        .Edges OR.W
        LEA saved,A0
        DATALDM (A0),D0,#31
        .include "capture.i"
observed_msg:
        .byte "OBS bank_integer",10,0
        .align 4
saved:
        .for 32
        .long 0
        .endfor
initial:
        .long $7fffff7f,$06070809,$0708090a,$08090a0b
        .long $090a0b0c,$0a0b0c0d,$00000013,$00000001
        .long $80000080,$0e0f1011,$0f101112,$10111213
        .long $11121314,$12131415,$13141516,$80008080
        .long $00000000,$16171819,$1718191a,$18191a1b
        .long $191a1b1c,$1a1b1c1d,$1b1c1d1e,$7fff7fff
        .long $ffffffff,$1e1f2021,$1f202122,$20212223
        .long $21222324,$22232425,$23242526,$1234ab81
results:
        .long $a5a5a5a5
observed:
        .for 1296
        .long $cccccccc
        .endfor
        .long $5a5a5a5a
results_end:
        .endsection
        .place code in ram
        .output "build/bank_integer.hunk", format=hunk, sections=code
.endmodule
