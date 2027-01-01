        .region ram, $0000, $ffff
        .section code, kind=code
SysBase = 4
OpenLibrary = -552
CloseLibrary = -414
PutStr = -948
BlockBytes = 32*RegBytes
OriginOffset = 12+2*BlockBytes
RowBytes = 16+3*BlockBytes
Trial .macro first,second
        BSR prepare
        .word .first,.second
        BSR capture_row
.endmacro
start:
        MOVEM.L D2-D7/A2-A6,-(SP)
        LEA saved,A2
        BSR store_one_at_a_time
        LEA observed,A4
        ; Each file uses start / repeat 30/0, 31/1, 30/3, 30/16, 30/31.
