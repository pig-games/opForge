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
        DATASTM D0,#31,(A0)
        LEA observed,A1
        LEA initial,A0
        ; D6 sets X, V and C. Save all four possible aliases and the CCR.
Before .macro
        DATALDM (A0),D0,#31
        MOVE D6,CCR
.endmacro
After .macro
        MOVE CCR,D6
        ANDI.L #$1f,D6
        DATASTM D7,#0,(A1)+
        DATASTM D15,#0,(A1)+
        DATASTM D23,#0,(A1)+
        DATASTM D31,#0,(A1)+
        MOVE.L D6,(A1)+
.endmacro
Unary .macro op
        .Before
        .op D7
        .After
        .Before
        .op D15
        .After
        .Before
        .op D23
        .After
        .Before
        .op D31
        .After
.endmacro
Constant .macro op,value
        .Before
        .op #.value,D7
        .After
        .Before
        .op #.value,D15
        .After
        .Before
        .op #.value,D23
        .After
        .Before
        .op #.value,D31
        .After
.endmacro
        .Unary CLR.B
        .Unary CLR.W
        .Unary CLR.L
        .Unary NEG.B
        .Unary NEG.W
        .Unary NEG.L
        .Unary NOT.B
        .Unary NOT.W
        .Unary NOT.L
        .Unary TST.B
        .Unary TST.W
        .Unary TST.L
        .Unary SWAP
        .Unary EXT.W
        .Unary EXT.L
        .Unary EXTB.L
        .Unary EXTUB.L
        .Unary EXTUW.L
        .Constant MOVEQ,-128
        .Constant MOVEQ,127
        .Constant ADDIW.L,-32768
        .Constant ADDIW.L,-1
        .Constant ADDIW.L,0
        .Constant ADDIW.L,32767
        .Constant CMPIW.L,-32768
        .Constant CMPIW.L,-1
        .Constant CMPIW.L,0
        .Constant CMPIW.L,32767
        .Constant MOVIW.L,-32768
        .Constant MOVIW.L,-1
        .Constant MOVIW.L,0
        .Constant MOVIW.L,32767
        LEA saved,A0
        DATALDM (A0),D0,#31
        .include "capture.i"
observed_msg:
        .byte "OBS bank_single",10,0
        .align 4
saved:
        .for 32
        .long 0
        .endfor
initial:
        .long $05060708,$06070809,$0708090a,$08090a0b
        .long $090a0b0c,$0a0b0c0d,$00000013,$7fffffff
        .long $0d0e0f10,$0e0f1011,$0f101112,$10111213
        .long $11121314,$12131415,$13141516,$80008080
        .long $15161718,$16171819,$1718191a,$18191a1b
        .long $191a1b1c,$1a1b1c1d,$1b1c1d1e,$12340000
        .long $1d1e1f20,$1e1f2021,$1f202122,$20212223
        .long $21222324,$22232425,$23242526,$ffff8000
results:
        .long $a5a5a5a5
observed:
        .for 640
        .long $cccccccc
        .endfor
        .long $5a5a5a5a
results_end:
        .endsection
        .place code in ram
        .output "build/bank_single.hunk", format=hunk, sections=code
.endmodule
