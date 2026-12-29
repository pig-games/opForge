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
Calculate .macro src,middle,dst
        VADD.B .src,.middle,.dst
        VSTOREM .dst,#0,(A1)+
        VADD.W .src,.middle,.dst
        VSTOREM .dst,#0,(A1)+
        VSUB.B .src,.middle,.dst
        VSTOREM .dst,#0,(A1)+
        VSUB.W .src,.middle,.dst
        VSTOREM .dst,#0,(A1)+
        VADDUS.B .src,.middle,.dst
        VSTOREM .dst,#0,(A1)+
        VADDUS.W .src,.middle,.dst
        VSTOREM .dst,#0,(A1)+
        VSUBUS.B .src,.middle,.dst
        VSTOREM .dst,#0,(A1)+
        VSUBUS.W .src,.middle,.dst
        VSTOREM .dst,#0,(A1)+
        VAVG.B .src,.middle,.dst
        VSTOREM .dst,#0,(A1)+
.endmacro
        .include "vector_sources.i"
        .include "capture.i"
observed_msg:
        .byte "OBS vector_math",10,0
        .align 4
saved:
        .for 24
        .long 0
        .endfor
first:
        .long $ff0100ff,$80007ffe,$0102fffe,$40c07f81
second:
        .long $02fe0101,$8002ff01,$0301ffff,$c0418103
decoy:
        .long $5a5a5a5a,$5a5a5a5a,$5a5a5a5a,$5a5a5a5a
results:
        .long $a5a5a5a5
observed:
        .for 144
        .long $cccccccc
        .endfor
        .long $5a5a5a5a
results_end:
        .endsection
        .place code in ram
        .output "build/vector_math.hunk", format=hunk, sections=code
.endmodule
