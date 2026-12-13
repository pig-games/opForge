; SPDX-License-Identifier: GPL-3.0-or-later
; Import only the helpers you need, e.g. .use compat.mot (EVEN, DC.W, DCB.L).
; The 68000 mot adapter checks the call before these statements expand.
.syntax opforge
.module compat.mot
    .pub
    .statement INCLUDE str:path
        .include .callerpath(".path")
    .endstatement

    .statement INCBIN str:path
        .incbin .callerpath(".path")
    .endstatement

    .statement EVEN
        .fill byte, $ & 1, 0
    .endstatement

    .statement DCB.B word:count "," byte:value
        .fill byte, .count, .value
    .endstatement

    ; Keep layout checks in the source after Expand statement in place.
    .statement CNOP byte:offset "," byte:boundary
        .if ((.offset - $) & (.boundary - 1)) > 1
            .error "CNOP padding differs with -devpac"
        .endif
        .fill byte, (.offset - $) & (.boundary - 1), 0
    .endstatement

    .statement DC.B List<expr>:values
        .byte .values
    .endstatement

    .statement DC.W List<expr>:values
        .if $ & 1
            .error "DC.W requires an even address"
        .endif
        .word .values
    .endstatement

    .statement DC.L List<expr>:values
        .if $ & 1
            .error "DC.L requires an even address"
        .endif
        .long .values
    .endstatement

    .statement DCB.W word:count "," word:value
        .if $ & 1
            .error "DCB.W requires an even address"
        .endif
        .fill word, .count, .value
    .endstatement

    .statement DCB.L word:count "," long:value
        .if $ & 1
            .error "DCB.L requires an even address"
        .endif
        .fill long, .count, .value
    .endstatement

    .statement DCB.B word:count
        .fill byte, .count, 0
    .endstatement

    .statement DS.B word:count
        .fill byte, .count, 0
    .endstatement

    .statement DCB.W word:count
        .if $ & 1
            .error "DCB.W requires an even address"
        .endif
        .fill word, .count, 0
    .endstatement

    .statement DS.W word:count
        .if $ & 1
            .error "DS.W requires an even address"
        .endif
        .fill word, .count, 0
    .endstatement

    .statement DCB.L word:count
        .if $ & 1
            .error "DCB.L requires an even address"
        .endif
        .fill long, .count, 0
    .endstatement

    .statement DS.L word:count
        .if $ & 1
            .error "DS.L requires an even address"
        .endif
        .fill long, .count, 0
    .endstatement
.endmodule
