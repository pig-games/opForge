; SPDX-License-Identifier: GPL-3.0-or-later
; Standard forms are implicit in the 68000 mot profile. Import aliases explicitly.
; The 68000 mot adapter checks the call before these statements expand.
.syntax opforge
.module compat.mot
    .pub
    .statement XREF List<ident>:names
        .for name in .names
            .extern .name, allow_absolute
        .endfor
    .endstatement

    .statement XDEF List<ident>:names
        .for name in .names
            .export .name
        .endfor
    .endstatement

    ; One flag in the caller's module, shared across includes and overloads.
    ; The profile initializes it once per pass. Only the final close is implicit.
    .statement SECTION ident:part "," "code"
__mot_section_open :?= 0
        .if __mot_section_open
            .endsection
        .endif
__mot_section_open := 1
        .section .part,kind=code,memory=any,autoclose
    .endstatement

    .statement SECTION ident:part "," "code_c"
__mot_section_open :?= 0
        .if __mot_section_open
            .endsection
        .endif
__mot_section_open := 1
        .section .part,kind=code,memory=chip,autoclose
    .endstatement

    .statement SECTION ident:part "," "code_f"
__mot_section_open :?= 0
        .if __mot_section_open
            .endsection
        .endif
__mot_section_open := 1
        .section .part,kind=code,memory=fast,autoclose
    .endstatement

    .statement SECTION ident:part "," "data"
__mot_section_open :?= 0
        .if __mot_section_open
            .endsection
        .endif
__mot_section_open := 1
        .section .part,kind=data,memory=any,autoclose
    .endstatement

    .statement SECTION ident:part "," "data_c"
__mot_section_open :?= 0
        .if __mot_section_open
            .endsection
        .endif
__mot_section_open := 1
        .section .part,kind=data,memory=chip,autoclose
    .endstatement

    .statement SECTION ident:part "," "data_f"
__mot_section_open :?= 0
        .if __mot_section_open
            .endsection
        .endif
__mot_section_open := 1
        .section .part,kind=data,memory=fast,autoclose
    .endstatement

    .statement SECTION ident:part "," "bss"
__mot_section_open :?= 0
        .if __mot_section_open
            .endsection
        .endif
__mot_section_open := 1
        .section .part,kind=bss,memory=any,autoclose
    .endstatement

    .statement SECTION ident:part "," "bss_c"
__mot_section_open :?= 0
        .if __mot_section_open
            .endsection
        .endif
__mot_section_open := 1
        .section .part,kind=bss,memory=chip,autoclose
    .endstatement

    .statement SECTION ident:part "," "bss_f"
__mot_section_open :?= 0
        .if __mot_section_open
            .endsection
        .endif
__mot_section_open := 1
        .section .part,kind=bss,memory=fast,autoclose
    .endstatement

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
    .statement SHORT_BEQ ident:target
        beq.s .target
    .endstatement

    .statement SHORT_BCS ident:target
        bcs.s .target
    .endstatement

    .statement RESTORE_A "(sp)+" "," "a"[{byte:dst}]
        movea.l (sp)+,a.dst
    .endstatement

    ; Field offsets live in the importing module. These emit no bytes.
    .statement STRUCTURE ident:name "," long:base
.name = 0
SOFFSET := .base
    .endstatement

    .statement APTR ident:field
.field = SOFFSET
SOFFSET := SOFFSET+4
    .endstatement

    .statement BYTE ident:field
.field = SOFFSET
SOFFSET := SOFFSET+1
    .endstatement

    .statement UBYTE ident:field
.field = SOFFSET
SOFFSET := SOFFSET+1
    .endstatement

    .statement WORD ident:field
.field = SOFFSET
SOFFSET := SOFFSET+2
    .endstatement

    .statement UWORD ident:field
.field = SOFFSET
SOFFSET := SOFFSET+2
    .endstatement

    .statement LONG ident:field
.field = SOFFSET
SOFFSET := SOFFSET+4
    .endstatement

    .statement ULONG ident:field
.field = SOFFSET
SOFFSET := SOFFSET+4
    .endstatement

    .statement ENUM
EOFFSET := 0
    .endstatement

    .statement ENUM long:base
EOFFSET := .base
    .endstatement

    .statement EITEM ident:item
.item = EOFFSET
EOFFSET := EOFFSET+1
    .endstatement

    .statement STRUCT ident:field "," long:amount
.field = SOFFSET
SOFFSET := SOFFSET+.amount
    .endstatement

    .statement LABEL ident:field
.field = SOFFSET
    .endstatement

    .statement BITDEF ident:base "," ident:field "," byte:bit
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
        .byte .checked(.values)
    .endstatement

    .statement DC.W List<expr>:values
        .if $ & 1
            .error "DC.W requires an even address"
        .endif
        .word .checked(.values)
    .endstatement

    .statement DC.L List<expr>:values
        .if $ & 1
            .error "DC.L requires an even address"
        .endif
        .long .checked(.values)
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
        .res byte, .count, 0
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
        .res word, .count, 0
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
        .res long, .count, 0
    .endstatement
.endmodule
