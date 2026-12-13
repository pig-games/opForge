; This child is syntactically valid but would fail if expanded. Merely walking
; the captured list must neither expand the invocation nor emit its instruction.
NEVER .macro first, second, List<Instruction> content
    .byte this_symbol_must_remain_undefined
    .splice .content
.endmacro

INSPECT .macro List<Instruction> content
    .byte .len(.content)
    .for instruction in .content
        .if .instruction.mnemonic == "NEVER"
            .byte 1
        .else
            .if .instruction.text == "move.l d0,d1"
                .byte 2
            .else
                .byte 255
            .endif
        .endif
    .endfor
.endmacro

    .INSPECT content=.block
        .NEVER 3, 7, move.l d0,d1
        move.l d0,d1
    .bend
