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
        VSTOREM V0,#0,(A0)+
        VSTOREM V8,#0,(A0)+
        VSTOREM V15,#0,(A0)+
        VSTOREM V24,#0,(A0)+
        VSTOREM V31,#0,(A0)+
        LEA observed,A1
        ; Set both bits on either side of the 64-bit boundary.
        ; Use the same input for C2P and P2C, with B field zero.
SetUp .macro
        LEA decoy,A0
        VLOADM (A0),V0,#0
        VLOADM (A0),V8,#0
        VLOADM (A0),V15,#0
        VLOADM (A0),V24,#0
        VLOADM (A0),V31,#0
        LEA initial,A0
.endmacro
Convert .macro src,dst
        VLSR1 .src,.dst
        VSTOREM .dst,#0,(A1)+
        VLSL1 .src,.dst
        VSTOREM .dst,#0,(A1)+
        C2P .src,V0,.dst
        VSTOREM .dst,#0,(A1)+
        P2C .src,V0,.dst
        VSTOREM .dst,#0,(A1)+
.endmacro
        .SetUp
        VLOADM (A0),V31,#0
        .Convert(V31,V8)
        VSTOREM V0,#0,(A1)+
        VSTOREM V15,#0,(A1)+
        VSTOREM V24,#0,(A1)+
        VSTOREM V31,#0,(A1)+

        .SetUp
        VLOADM (A0),V15,#0
        .Convert(V15,V24)
        VSTOREM V0,#0,(A1)+
        VSTOREM V8,#0,(A1)+
        VSTOREM V15,#0,(A1)+
        VSTOREM V31,#0,(A1)+

        .SetUp
        .Convert((A0),V24)
        VSTOREM V0,#0,(A1)+
        VSTOREM V8,#0,(A1)+
        VSTOREM V15,#0,(A1)+
        VSTOREM V31,#0,(A1)+

        LEA saved,A0
        VLOADM (A0)+,V0,#0
        VLOADM (A0)+,V8,#0
        VLOADM (A0)+,V15,#0
        VLOADM (A0)+,V24,#0
        VLOADM (A0)+,V31,#0
        .include "capture.i"
observed_msg:
        .byte "OBS vector_bits",10,0
        .align 4
saved:
        .for 20
        .long 0
        .endfor
initial:
        .long $83024110,$c02f8701,$b24628cc,$1f0237e5
decoy:
        .long $12345678,$01234567,$abcdef00,$98765432
results:
        .long $a5a5a5a5
observed:
        .for 96
        .long $cccccccc
        .endfor
        .long $5a5a5a5a
results_end:
        .endsection
        .place code in ram
        .output "build/vector_bits.hunk", format=hunk, sections=code
.endmodule
