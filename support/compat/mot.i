; SPDX-License-Identifier: GPL-3.0-or-later
; Standard forms are implicit in the 68000 mot profile. Import aliases explicitly.
; The 68000 mot adapter checks the call before these statements expand.
.syntax opforge
.module compat.mot
    .pub
    .statement EQU label:name expr:value
        .name = .value
    .endstatement

    .statement SET label:name expr:value
        .name := .value
    .endstatement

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

    .priv
    ; One flag in the caller's module, shared across includes and overloads.
    ; The profile initializes it once per pass. Only the final close is implicit.
    MotSwitchSection .segment
        __mot_section_open :?= 0
        .if (__mot_section_open)
            .endsection
        .endif
        __mot_section_open := 1
    .endsegment

    MotField .segment field, amount
        .field = SOFFSET
        SOFFSET += .amount
    .endsegment

    MotRequireEven .segment operation
        .if ($ & 1)
            .error ".operation requires an even address"
        .endif
    .endsegment

    .pub
    .statement SECTION ident:part "," i"code"
        .MotSwitchSection
        .section .part,kind=code,memory=any,autoclose
    .endstatement

    .statement SECTION ident:part "," i"code_c"
        .MotSwitchSection
        .section .part,kind=code,memory=chip,autoclose
    .endstatement

    .statement SECTION ident:part "," i"code_f"
        .MotSwitchSection
        .section .part,kind=code,memory=fast,autoclose
    .endstatement

    .statement SECTION ident:part "," i"data"
        .MotSwitchSection
        .section .part,kind=data,memory=any,autoclose
    .endstatement

    .statement SECTION ident:part "," i"data_c"
        .MotSwitchSection
        .section .part,kind=data,memory=chip,autoclose
    .endstatement

    .statement SECTION ident:part "," i"data_f"
        .MotSwitchSection
        .section .part,kind=data,memory=fast,autoclose
    .endstatement

    .statement SECTION ident:part "," i"bss"
        .MotSwitchSection
        .section .part,kind=bss,memory=any,autoclose
    .endstatement

    .statement SECTION ident:part "," i"bss_c"
        .MotSwitchSection
        .section .part,kind=bss,memory=chip,autoclose
    .endstatement

    .statement SECTION ident:part "," i"bss_f"
        .MotSwitchSection
        .section .part,kind=bss,memory=fast,autoclose
    .endstatement

    .statement INCLUDE str:path
        .include .callerpath(".path")
    .endstatement

    .statement INCBIN str:path
        .incbin .callerpath(".path")
    .endstatement

    ; The adapter checks register classes. Only the register prefixes fold.
    .statement MOVE.L i"d"[{byte:src}] "," i"a"[{byte:dst}]
        movea.l d.src,a.dst
    .endstatement

    .statement MOVE.W i"d"[{byte:src}] "," i"a"[{byte:dst}]
        movea.w d.src,a.dst
    .endstatement

    ; vasm stores the register number verbatim. The PRM uses only bits 9..8.
    .statement MOT_MASK3 i"d"[{byte:src}] "," i"d"[{byte:mask}] "," i"(a"[{byte:base}] ")+"
        .warning "STOREM3 preserves the raw register field. Only its low two bits select the mask."
        storem3.raw d.src,d.mask,(a.base)+
    .endstatement

    ; The Desktop speed preset supplies checked immediates and destinations.
    ; Encoding and range checks still belong to ordinary CPU instructions.
    .statement SPEED_MOVEQ long:value "," ident:dst
        moveq #.value,.dst
    .endstatement

    .statement SPEED_TSTW ident:dst
        tst.w .dst
    .endstatement

    .statement SPEED_ADDIW word:pattern "," ident:dst
        addiw.l #.pattern,.dst
    .endstatement

    .statement SPEED_CMPIW word:pattern "," ident:dst
        cmpiw.l #.pattern,.dst
    .endstatement

    .statement SPEED_CMPIW word:pattern "," word:offset "," ident:base
        cmpiw.l #.pattern,.offset(.base)
    .endstatement

    .statement SPEED_ADDB byte:value "," expr:dst
        addq.b #.value,.dst
    .endstatement

    .statement SPEED_ADDW byte:value "," expr:dst
        addq.w #.value,.dst
    .endstatement

    .statement SPEED_ADDL byte:value "," expr:dst
        addq.l #.value,.dst
    .endstatement

    .statement SPEED_SUBB byte:value "," expr:dst
        subq.b #.value,.dst
    .endstatement

    .statement SPEED_SUBW byte:value "," expr:dst
        subq.w #.value,.dst
    .endstatement

    .statement SPEED_SUBL byte:value "," expr:dst
        subq.l #.value,.dst
    .endstatement

    ; Select these explicitly, e.g. .use compat.mot (SHORT_BEQ as BEQ).
    ; The normal branch encoder still checks the displacement.
    .statement SHORT_BEQ ident:target
        beq.s .target
    .endstatement

    .statement SHORT_BCS ident:target
        bcs.s .target
    .endstatement

    .statement WORD_FMUL "#"[{word:value}] "," ident:dst
        fmul.w #.value,.dst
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
        .MotField .field, 4
    .endstatement

    .statement BYTE ident:field
        .MotField .field, 1
    .endstatement

    .statement UBYTE ident:field
        .MotField .field, 1
    .endstatement

    .statement WORD ident:field
        .MotField .field, 2
    .endstatement

    .statement UWORD ident:field
        .MotField .field, 2
    .endstatement

    .statement LONG ident:field
        .MotField .field, 4
    .endstatement

    .statement ULONG ident:field
        .MotField .field, 4
    .endstatement

    .statement ENUM
        EOFFSET := 0
    .endstatement

    .statement ENUM long:base
        EOFFSET := .base
    .endstatement

    .statement EITEM ident:item
        .item = EOFFSET
        EOFFSET += 1
    .endstatement

    .statement STRUCT ident:field "," long:amount
        .MotField .field, .amount
    .endstatement

    .statement LABEL ident:field
        .field = SOFFSET
    .endstatement

    .statement BITDEF ident:base "," ident:field "," byte:bit
        .{base}B_.{field} = .bit
        .{base}F_.{field} = 1<<.bit
    .endstatement

    .statement EVEN
        .align 2, 0
    .endstatement

    .statement DCB.B word:count "," byte:value
        .fill byte, .count, .value
    .endstatement

    ; Keep layout checks in the source after Expand statement in place.
    .statement CNOP byte:offset "," byte:boundary
        .if ((.offset - $) & (.boundary - 1)) > 1
            .error "CNOP padding differs with -devpac"
        .endif
        .align .boundary, 0, .offset
    .endstatement

    .statement DC.B List<expr>:values
        .byte .checked(.values)
    .endstatement

    .statement DC.W List<expr>:values
        .MotRequireEven DC.W
        .word .checked(.values)
    .endstatement

    .statement DC.L List<expr>:values
        .MotRequireEven DC.L
        .long .checked(.values)
    .endstatement

    .statement DCB.W word:count "," word:value
        .MotRequireEven DCB.W
        .fill word, .count, .value
    .endstatement

    .statement DCB.L word:count "," long:value
        .MotRequireEven DCB.L
        .fill long, .count, .value
    .endstatement

    .statement DCB.B word:count
        .fill byte, .count, 0
    .endstatement

    .statement DS.B expr:count
        .res byte, .count, 0
    .endstatement

    .statement DCB.W word:count
        .MotRequireEven DCB.W
        .fill word, .count, 0
    .endstatement

    .statement DS.W expr:count
        .MotRequireEven DS.W
        .res word, .count, 0
    .endstatement

    .statement DCB.L word:count
        .MotRequireEven DCB.L
        .fill long, .count, 0
    .endstatement

    .statement DS.L expr:count
        .MotRequireEven DS.L
        .res long, .count, 0
    .endstatement
.endmodule
