.module main
; Diagnostic: independent MAC operations and read-clear behavior.
; Record returned accumulator words without assuming a particular slice.
        .cpu 68080
        .fpu 68080
        .region ram, $0000, $ffff
        .section code, kind=code
SysBase = 4
OpenLibrary = -552
CloseLibrary = -414
PutStr = -948
Prepare .macro left,right
        MOVEC ACC0,D2
        MOVEC ACC1,D2
        MOVEQ #0,D2
        MOVE.L #.left,D0
        MOVE.L #.right,D1
.endmacro
Record .macro destination
        LEA .destination,A0
        MOVEC ACC0,D2
        MOVE.L D2,(A0)+
        MOVEC ACC0,D2
        MOVE.L D2,(A0)+
        MOVEC ACC1,D2
        MOVE.L D2,(A0)+
        MOVEC ACC1,D2
        MOVE.L D2,(A0)+
.endmacro
start:
        MOVEM.L D2-D7/A2-A6,-(SP)
        LEA saved,A0
        DATASTM D17,#0,(A0)
        MOVEC ACC0,D5
        MOVEC ACC1,D6
        .Prepare $40000000,$40000000
        MAAC D0,D1,ACC0
        .Record result_original_product
        .Prepare $12345678,$23456788
        MAAC D0,D1,ACC0
        .Record result_mixed_product
        .Prepare $12345678,$23456788
        MAAAC D0,D1,ACC0,ACC0
        .Record result_add_same
        .Prepare $12345678,$23456788
        MSAC D0,D1,ACC0
        .Record result_subtract
        .Prepare $12345678,$23456788
        MSSAC D0,D1,ACC0,ACC0
        .Record result_subtract_same
        .Prepare $12345678,$23456788
        MASAC D0,D1,ACC0,ACC1
        .Record result_mixed_targets
        .Prepare $12345678,$23456788
        MAAAC D0,D1,ACC0,ACC1
        .Record result_add_both
        .Prepare $12345678,$23456788
        MSSAC D0,D1,ACC0,ACC1
        .Record result_subtract_both
        .Prepare $12345678,$11a2b3c4
        MAAC D0,D1<<,ACC0
        .Record result_left_shift
        .Prepare $12345678,$11a2b3c4
        MAAC D0,D1,ACC0
        .Record result_half_product
        .Prepare $12345678,$23456788
        MOVEX.L D1,D17
        MAAC D0,D17>>,ACC0
        .Record result_high_right_shift
        .Prepare $12345678,$00000000
        MOVEC D0,ACC0
        .Record result_direct_write
        LEA saved,A0
        DATALDM (A0),D17,#0
        ; MSAC reinstates the visible words only. The first reads lose hidden bits.
        MOVE.L #$80000000,D1
        MSAC D5,D1<<,ACC0
        MSAC D6,D1<<,ACC1
        .include "capture.i"
observed_msg:
        .byte "OBS mac_diagnostic",10,0
        .align 4
saved:
        .long 0
results:
result_original_product:
        .long 0,0,0,0
result_mixed_product:
        .long 0,0,0,0
result_add_same:
        .long 0,0,0,0
result_subtract:
        .long 0,0,0,0
result_subtract_same:
        .long 0,0,0,0
result_mixed_targets:
        .long 0,0,0,0
result_add_both:
        .long 0,0,0,0
result_subtract_both:
        .long 0,0,0,0
result_left_shift:
        .long 0,0,0,0
result_half_product:
        .long 0,0,0,0
result_high_right_shift:
        .long 0,0,0,0
result_direct_write:
        .long 0,0,0,0
results_end:
        .endsection
        .place code in ram
        .output "build/mac_diagnostic.hunk", format=hunk, sections=code
.endmodule
