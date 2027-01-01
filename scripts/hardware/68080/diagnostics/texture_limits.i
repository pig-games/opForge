; A10 can select A12 for Y on Core 13035. Keep both upper coordinates
; distinct and in bounds even if the core also selects A11 for X.
; Uses A0/A1 and eight stack bytes until RestoreUpperXY.
BoundUpperXY .macro
        LEA (A11),A0
        LEA (A12),A1
        MOVEM.L A0-A1,-(SP)
        MOVEA.L #$00028000,A0
        LEA 0(A0),A11
        MOVEA.L #$00014000,A0
        LEA 0(A0),A12
.endmacro
RestoreUpperXY .macro
        MOVEM.L (SP)+,A0-A1
        LEA 0(A0),A11
        LEA 0(A1),A12
.endmacro
; Some TEX operations to D1 take the high bytes from the stride bank.
; Reserve the first three longs at saved for those alternate sources.
LoadD1Aliases .macro addr
        DATALDM (.addr)+,D9,#0
        DATALDM (.addr)+,D17,#0
        DATALDM (.addr)+,D25,#0
.endmacro
SeedD1Aliases .macro
        LEA saved,A0
        DATASTM D9,#0,(A0)+
        DATASTM D17,#0,(A0)+
        DATASTM D25,#0,(A0)+
        LEA d1_aliases,A1
        .LoadD1Aliases A1
.endmacro
