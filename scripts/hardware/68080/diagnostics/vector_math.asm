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
        ; Save each touched vector separately. Use low address registers throughout.
        LEA saved,A0
        VSTOREM V0,#0,(A0)+
        VSTOREM V8,#0,(A0)+
        VSTOREM V15,#0,(A0)+
        VSTOREM V16,#0,(A0)+
        VSTOREM V24,#0,(A0)+
        VSTOREM V31,#0,(A0)+
        LEA observed,A1
        ; Both input halves differ. Initialize possible bank aliases as decoys.
Seed .macro middle
        LEA decoy,A0
        VLOADM (A0),V0,#0
        VLOADM (A0),V8,#0
        VLOADM (A0),V15,#0
        VLOADM (A0),V16,#0
        VLOADM (A0),V24,#0
        VLOADM (A0),V31,#0
        LEA second,A0
        VLOADM (A0),.middle,#0
        LEA first,A0
.endmacro
Arithmetic .macro src,middle,dst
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
        ; Follow each group with both input vectors and the other destination bank.
        .Seed V31
        VLOADM (A0),V16,#0
        .Arithmetic V16,V31,V8
        VSTOREM V16,#0,(A1)+
        VSTOREM V31,#0,(A1)+
        VSTOREM V24,#0,(A1)+

        .Seed V15
        VLOADM (A0),V0,#0
        .Arithmetic V0,V15,V24
        VSTOREM V0,#0,(A1)+
        VSTOREM V15,#0,(A1)+
        VSTOREM V8,#0,(A1)+

        .Seed V31
        .Arithmetic((A0),V31,V24)
        VLOADM (A0),V0,#0
        VSTOREM V0,#0,(A1)+
        VSTOREM V31,#0,(A1)+
        VSTOREM V8,#0,(A1)+
        LEA saved,A0
        VLOADM (A0)+,V0,#0
        VLOADM (A0)+,V8,#0
        VLOADM (A0)+,V15,#0
        VLOADM (A0)+,V16,#0
        VLOADM (A0)+,V24,#0
        VLOADM (A0)+,V31,#0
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
