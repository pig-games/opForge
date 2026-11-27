.module main
.cpu 68000

OPEN_LIBRARY = -552
CLOSE_LIBRARY = -414
REMOVE_LIBRARY = -402
FIND_NAME = -276
FORBID = -132
PERMIT = -138
EXEC_LIB_LIST = 378
ANSWER = -30
DOUBLE = -36

.section code, kind=code
    movem.l d2-d3/a2-a3/a6, -(sp)
    movea.l 4.w, a3
    movea.l a3, a6
    lea libraryPath(pc), a1
    moveq #1, d0
    jsr OPEN_LIBRARY(a6)
    tst.l d0
    beq.w failed
    movea.l d0, a2
    cmpi.w #1, 20(a2)
    bne.w failed
    cmpi.w #2, 22(a2)
    bne.w failed

    lea libraryPath(pc), a1
    moveq #2, d0
    jsr OPEN_LIBRARY(a6)
    tst.l d0
    bne.w failed

    lea libraryPath(pc), a1
    moveq #1, d0
    jsr OPEN_LIBRARY(a6)
    cmp.l a2, d0
    bne.w failed
    movea.l a2, a6
    jsr ANSWER(a6)
    cmpi.l #42, d0
    bne.w failed
    jsr DOUBLE(a6)
    cmpi.l #84, d0
    bne.w failed
    move.l d0, d3

    ; Request expunge while both opens are active. One close keeps the
    ; other handle callable. The final close removes the library node.
    movea.l a3, a6
    movea.l a2, a1
    jsr REMOVE_LIBRARY(a6)
    movea.l a2, a1
    jsr CLOSE_LIBRARY(a6)
    movea.l a2, a6
    jsr ANSWER(a6)
    cmpi.l #42, d0
    bne.s failed
    movea.l a3, a6
    movea.l a2, a1
    jsr CLOSE_LIBRARY(a6)
    jsr FORBID(a6)
    lea EXEC_LIB_LIST(a6), a0
    lea libraryName(pc), a1
    jsr FIND_NAME(a6)
    move.l d0, d2
    jsr PERMIT(a6)
    tst.l d2
    bne.s failed

    ; The separate image can be loaded again after expunge.
    lea libraryPath(pc), a1
    moveq #1, d0
    jsr OPEN_LIBRARY(a6)
    tst.l d0
    beq.s failed
    movea.l d0, a2
    movea.l a2, a1
    jsr CLOSE_LIBRARY(a6)
    movea.l a2, a1
    jsr REMOVE_LIBRARY(a6)
    moveq #0, d0
    bra.s stop
failed:
    moveq #20, d0
stop:
    movem.l (sp)+, d2-d3/a2-a3/a6
    rts

libraryPath:
    .byte "Work:"
libraryName:
    .byte "arith.library", 0
    .align 2

.endsection

.output "caller.hunk", format=hunk, sections=code, debug=full
.endmodule
