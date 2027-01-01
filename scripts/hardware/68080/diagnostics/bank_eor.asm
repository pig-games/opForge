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
        ; The A6000 run used raw INT 285/287/289 words. These EOR mnemonics
        ; reproduce the same Hunk, including all swapped operand pairs.
        .include "bank_pairs.i"
Reverse .macro op
        .TestBanks .op,D0,D7
        .TestBanks .op,D8,D7
        .TestBanks .op,D16,D7
        .TestBanks .op,D24,D7
        .TestBanks .op,D0,D15
        .TestBanks .op,D8,D15
        .TestBanks .op,D16,D15
        .TestBanks .op,D24,D15
        .TestBanks .op,D0,D23
        .TestBanks .op,D8,D23
        .TestBanks .op,D16,D23
        .TestBanks .op,D24,D23
        .TestBanks .op,D0,D31
        .TestBanks .op,D8,D31
        .TestBanks .op,D16,D31
        .TestBanks .op,D24,D31
.endmacro
        .AllPairs EOR.B
        .Reverse EOR.B
        .AllPairs EOR.W
        .Reverse EOR.W
        .AllPairs EOR.L
        .Reverse EOR.L
        LEA saved,A0
        DATALDM (A0),D0,#31
        .include "capture.i"
observed_msg:
        .byte "OBS bank_eor",10,0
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
        .for 864
        .long $cccccccc
        .endfor
        .long $5a5a5a5a
results_end:
        .endsection
        .place code in ram
        .output "build/bank_eor.hunk", format=hunk, sections=code
.endmodule
