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
        DATASTM D15,#0,(A0)+
        DATASTM D23,#0,(A0)+
        DATASTM D31,#0,(A0)+
        VSTOREM V8,#0,(A0)+
        VSTOREM V24,#0,(A0)+
        LEA seeds,A0
        DATALDM (A0)+,D7,#0
        DATALDM (A0)+,D15,#0
        DATALDM (A0)+,D23,#0
        DATALDM (A0)+,D31,#0
        LEA observed,A1
        ; The opposite destination bank has a different byte pattern.
SeedPair .macro
        LEA decoys,A0
        VLOADM (A0)+,V8,#0
        VLOADM (A0)+,V24,#0
        LEA memory,A0
.endmacro
Broadcast .macro src,dst,other
        .SeedPair
        SPLATB .src,.dst
        VSTOREM .dst,#0,(A1)+
        SPLATW .src,.dst
        VSTOREM .dst,#0,(A1)+
        SPLATL .src,.dst
        VSTOREM .dst,#0,(A1)+
        VSTOREM .other,#0,(A1)+
.endmacro
        .Broadcast(D7,V24,V8)
        .Broadcast(D15,V8,V24)
        .Broadcast(D23,V24,V8)
        .Broadcast(D31,V8,V24)
        .Broadcast((A0),V24,V8)
        .SeedPair
        SPLATB #$a3,V8
        VSTOREM V8,#0,(A1)+
        SPLATW #$4e71,V8
        VSTOREM V8,#0,(A1)+
        SPLATL #$4e717000,V8
        VSTOREM V8,#0,(A1)+
        VSTOREM V24,#0,(A1)+
        DATASTM D7,#0,(A1)+
        DATASTM D15,#0,(A1)+
        DATASTM D23,#0,(A1)+
        DATASTM D31,#0,(A1)+
        LEA saved,A0
        DATALDM (A0)+,D15,#0
        DATALDM (A0)+,D23,#0
        DATALDM (A0)+,D31,#0
        VLOADM (A0)+,V8,#0
        VLOADM (A0)+,V24,#0
        .include "capture.i"
observed_msg:
        .byte "OBS vector_splat",10,0
        .align 4
saved:
        .for 11
        .long 0
        .endfor
seeds:
        .long $11223344,$55667788,$99aabbcc,$ddeeff01
memory:
        .long $cdef6789,$23452381,$aa5500ff,$0f0f1234
decoys:
        .long $08080808,$08080808,$08080808,$08080808
        .long $24242424,$24242424,$24242424,$24242424
results:
        .long $a5a5a5a5
observed:
        .for 100
        .long $cccccccc
        .endfor
        .long $5a5a5a5a
results_end:
        .endsection
        .place code in ram
        .output "build/vector_splat.hunk", format=hunk, sections=code
.endmodule
