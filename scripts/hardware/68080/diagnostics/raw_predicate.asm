.module main
; Finite FCMP and FTST. Read FPCR without writing it.
        .cpu 68080
        .fpu 68080
        .region ram, $0000, $ffff
        .section code, kind=code
SysBase = 4
OpenLibrary = -552
CloseLibrary = -414
PutStr = -948
Groups = 12
PrimeZero .macro
        MOVE.L #$a5c35a69,D1
        MOVEQ #3,D2
        FLOAD.D (A3),FP2
.endmacro
PrimeNonzero .macro
        MOVE.L #$5a96c3a5,D1
        MOVEQ #3,D2
        FLOAD.D (A4),FP17
.endmacro
SetThenBranch .macro
        .word $F241,$000E ; FSNE D1
        .word $F281,$0004 ; FBEQ over MOVEQ
        MOVEQ #15,D2
        MOVE.L D1,(A1)+
        MOVE.L D2,(A1)+
.endmacro
BranchThenSet .macro
        .word $F281,$0004 ; FBEQ over MOVEQ
        MOVEQ #15,D2
        .word $F241,$000E ; FSNE D1
        MOVE.L D1,(A1)+
        MOVE.L D2,(A1)+
.endmacro
start:
        MOVEM.L D2-D7/A2-A6,-(SP)
        LEA saved,A0
        FSTORE.D FP1,(A0)+
        FSTORE.D FP2,(A0)+
        FSTORE.D FP17,(A0)+
        FSTORE.D FP18,(A0)+
        LEA observed,A1
        FMOVE.L FPCR,D0
        MOVE.L D0,(A1)+
        LEA prime,A3
        LEA prime+8,A4
        LEA seeds,A0
        .for Groups
        MOVEA.L A0,A2
        FLOAD.D (A0)+,FP1
        FLOAD.D (A0)+,FP18
        .PrimeZero
        .word $FC41,$32ED ; FCMP FP1,FP18
        .SetThenBranch
        .PrimeNonzero
        .word $FC41,$32ED ; FCMP FP1,FP18
        .BranchThenSet
        .PrimeZero
        .word $FD02,$31ED ; FCMP FP18,FP1
        .SetThenBranch
        .PrimeNonzero
        .word $FD02,$31ED ; FCMP FP18,FP1
        .BranchThenSet
        .PrimeZero
        .word $FC52,$324D ; FCMP.D (A2),FP18
        .SetThenBranch
        .PrimeNonzero
        .word $FC52,$324D ; FCMP.D (A2),FP18
        .BranchThenSet
        .PrimeZero
        .word $FC01,$40ED ; FTST FP1
        .SetThenBranch
        .PrimeNonzero
        .word $FC01,$40ED ; FTST FP1
        .BranchThenSet
        .PrimeZero
        .word $FD02,$40ED ; FTST FP18
        .SetThenBranch
        .PrimeNonzero
        .word $FD02,$40ED ; FTST FP18
        .BranchThenSet
        .PrimeZero
        .word $FC12,$404D ; FTST.D (A2)
        .SetThenBranch
        .PrimeNonzero
        .word $FC12,$404D ; FTST.D (A2)
        .BranchThenSet
        FSTORE.D FP1,(A1)+
        FSTORE.D FP2,(A1)+
        FSTORE.D FP17,(A1)+
        FSTORE.D FP18,(A1)+
        .endfor
        FMOVE.L FPCR,D0
        MOVE.L D0,(A1)+
        LEA saved,A0
        FLOAD.D (A0)+,FP1
        FLOAD.D (A0)+,FP2
        FLOAD.D (A0)+,FP17
        FLOAD.D (A0)+,FP18
        .include "capture.i"
observed_msg:
        .byte "OBS raw_predicate",10,0
        .align 4
saved:
        .for 8
        .long 0
        .endfor
prime:
        .long 0,0,$40300000,0
seeds:
        ; FP1 and FP18. Positive, negative, equal and both zero signs.
        .long $40000000,0,$40200000,0
        .long $40200000,0,$40000000,0
        .long $40000000,0,$40000000,0
        .long $bff00000,0,$bff00000,0
        .long $c0200000,0,$c0000000,0
        .long $c0000000,0,$c0200000,0
        .long $00000000,0,$80000000,0
        .long $80000000,0,$00000000,0
        .long $00000000,0,$00000000,0
        .long $80000000,0,$80000000,0
        .long $80000000,0,$c0000000,0
        .long $40000000,0,$00000000,0
results:
        .long $a5a5a5a5
observed:
        .for Groups * 32 + 2
        .long $cccccccc
        .endfor
        .long $5a5a5a5a
results_end:
        .endsection
        .place code in ram
        .output "build/raw_predicate.hunk", format=hunk, sections=code
.endmodule
