; The outer list contains one immediate invocation. CHILD owns its inline list;
; the comma between d0,d1 must stay inside that instruction's operands.
PARENT .macro InstructionList content
    .byte .len(.content)
    .for instruction in .content
        .splice .instruction
    .endfor
.endmacro

CHILD .macro first, second, InstructionList content
    .byte .first, .second, .len(.content)
    .for instruction in .content
        .splice .instruction
    .endfor
.endmacro

    .PARENT content=.block
        .CHILD 3, 7, move.l d0,d1
    .bend
