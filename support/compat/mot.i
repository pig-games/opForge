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

    ; The adapter checks both register classes and normalizes their case.
    .statement MOVE.L "d"[{byte:src}] "," "a"[{byte:dst}]
        movea.l d.src,a.dst
    .endstatement

    .statement MOVE.W "d"[{byte:src}] "," "a"[{byte:dst}]
        movea.w d.src,a.dst
    .endstatement

    ; Select these explicitly, e.g. .use compat.mot (SHORT_BEQ as BEQ).
    ; The normal branch encoder still checks the displacement.
    .statement SHORT_BEQ long:target
        beq.s .target
    .endstatement

    .statement SHORT_BCS long:target
        bcs.s .target
    .endstatement

    .statement RESTORE_A "(sp)+" "," "a"[{byte:dst}]
        movea.l (sp)+,a.dst
    .endstatement

    ; Field offsets live in the importing module. These emit no bytes.
    .statement STRUCTURE long:name "," long:base
.name = 0
SOFFSET := .base
    .endstatement

    .statement APTR long:field
.field = SOFFSET
SOFFSET := SOFFSET+4
    .endstatement

    .statement BYTE long:field
.field = SOFFSET
SOFFSET := SOFFSET+1
    .endstatement

    .statement UBYTE long:field
.field = SOFFSET
SOFFSET := SOFFSET+1
    .endstatement

    .statement WORD long:field
.field = SOFFSET
SOFFSET := SOFFSET+2
    .endstatement

    .statement UWORD long:field
.field = SOFFSET
SOFFSET := SOFFSET+2
    .endstatement

    .statement LONG long:field
.field = SOFFSET
SOFFSET := SOFFSET+4
    .endstatement

    .statement ULONG long:field
.field = SOFFSET
SOFFSET := SOFFSET+4
    .endstatement

    .statement ENUM
EOFFSET := 0
    .endstatement

    .statement ENUM long:base
EOFFSET := .base
    .endstatement

    .statement EITEM long:item
.item = EOFFSET
EOFFSET := EOFFSET+1
    .endstatement

    .statement STRUCT long:field "," long:amount
.field = SOFFSET
SOFFSET := SOFFSET+.amount
    .endstatement

    .statement LABEL long:field
.field = SOFFSET
    .endstatement

    .statement BITDEF long:base "," long:field "," byte:bit
.{base}B_.{field} = .bit
.{base}F_.{field} = 1<<.bit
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
