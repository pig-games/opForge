; Ordinary source calls borrow the same named rows as selected output hooks.
; @opforge-owner: opforge.assembler.language.templates
	.priv
OrdinaryNamed	.struct
Common	.res NAMED_LOCAL_BYTES
Record	.long ?
Actuals	.res PARAM_LIMIT*named.ARGUMENT_BYTES
	.endstruct
ORDINARY_NAMED_BYTES = OrdinaryNamed.Actuals+PARAM_LIMIT*named.ARGUMENT_BYTES

; A0=Def,A1=scope,A3=call plan header,D7=validated argument count.
; A4=empty invocation,A5=record,A6=state.
; D0=status,D1=one when named binding handled the call, zero for positional.
; Other registers preserved. Positional-only calls retain their original path.
bindOrdinaryNamed	.block
	movem.l d2-d7/a0-a3/a5, -(sp)
	suba.w #ORDINARY_NAMED_BYTES, sp
	move.l a5, OrdinaryNamed.Record(sp)
	movea.l sp, a5
	move.l a0, NamedLocal.Definition(a5)
	move.l a1, NamedLocal.Scope(a5)
	move.l d7, NamedLocal.Count(a5)
	adda.w #plans.ROW_BYTES, a3
	lea OrdinaryNamed.Actuals(a5), a2
	moveq #0, d7
	moveq #0, d5
acquire
	cmp.l NamedLocal.Count(a5), d7
	bhs.w acquired
	cmpi.l #PARAM_LIMIT, d7
	bhs.w bad
	cmpi.w #9, plans.Row.Kind(a3)
	bne.w bad
	movea.l OrdinaryNamed.Record(a5), a1
	movea.l State.Plans(a6), a0
	movea.l memory.Block.Pointer(a0), a0
	bsr.w ordinaryArgument
	bne.w bad
	bsr.w collectBodyTail
	bne.w bad
	or.w named.Argument.Reserved(a2), d5
	adda.w #named.ARGUMENT_BYTES, a2
	adda.w #plans.ROW_BYTES, a3
	addq.l #1, d7
	bra.w acquire
acquired
	movea.l NamedLocal.Definition(a5), a3
	tst.l Def.DataList(a3)
	bne.w mapArguments
	tst.l Def.BodyParameter(a3)
	bne.w mapArguments
	tst.w d5
	beq.w positional
mapArguments
	cmpi.w #PARAM_LIMIT, Def.ParamCount(a3)
	bhi.w bad
	lea NamedLocal.Bindings(a5), a0
	moveq #PARAM_LIMIT-1, d0
clear
	clr.l (a0)+
	dbra d0, clear
	lea OrdinaryNamed.Actuals(a5), a2
	moveq #0, d7
	moveq #0, d6
	moveq #0, d5
map
	cmp.l NamedLocal.Count(a5), d7
	bhs.w bind
	tst.w named.Argument.Reserved(a2)
	bne.w namedValue
	tst.w d5
	bne.w bad
	move.w d6, d2
	addq.w #1, d6
	bra.w selected
namedValue
	moveq #1, d5
	moveq #0, d2
formal
	cmp.w Def.ParamCount(a3), d2
	bhs.w bad
	move.w d2, d0
	add.w d0, d0
	moveq #0, d1
	move.w Def.Parameter(a3, d0.w), d1
	moveq #0, d0
	move.w named.Argument.Key(a2), d0
	movea.l NamedLocal.Scope(a5), a0
	bsr.w parameterEqual
	beq.w selected
	addq.w #1, d2
	bra.w formal
selected
	cmp.w Def.ParamCount(a3), d2
	bhs.w bad
	lsl.w #2, d2
	lea NamedLocal.Bindings(a5), a0
	tst.l 0(a0, d2.w)
	bne.w bad
	move.l a2, 0(a0, d2.w)
	adda.w #named.ARGUMENT_BYTES, a2
	addq.l #1, d7
	bra.w map
bind
	bsr.w bindNamedValues
	bne.w bad
	moveq #1, d1
	moveq #0, d0
	bra.w done
positional
	moveq #0, d1
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	adda.w #ORDINARY_NAMED_BYTES, sp
	movem.l (sp)+, d2-d7/a0-a3/a5
	tst.l d0
	rts
	.bend  ; bindOrdinaryNamed

; A0=plan arena,A1=writer record,A2=destination row,A3=argument plan row.
; Project exact packed/text spans. Reserved=one means a named actual.
; A leading name/EQ is named only for a single authored '='; '==' retains
; ordinary expression semantics even when its packed operator is identical.
; D0/status; other registers preserved. No source or plan pointer escapes caller.
ordinaryArgument	.block
	movem.l d1-d4/a0-a1, -(sp)
	move.l plans.Row.PackedStart(a3), d0
	adda.l d0, a1
	move.l a1, named.Argument.Packed(a2)
	move.l plans.Row.PackedEnd(a3), d1
	sub.l d0, d1
	move.l a1, d2
	add.l d1, d2
	move.l d2, named.Argument.PackedEnd(a2)
	move.l plans.Row.SpellingStart(a3), d0
	adda.l d0, a0
	move.l a0, named.Argument.Text(a2)
	move.l plans.Row.SpellingEnd(a3), d3
	sub.l d0, d3
	move.l d3, named.Argument.TextBytes(a2)
	clr.w named.Argument.Key(a2)
	clr.w named.Argument.Reserved(a2)
	cmpi.l #source.NAME_TOKEN_BYTES+1, d1
	blo.w positional
	cmpi.b #source.TOKEN_NAME_MAX, (a1)
	bhi.w positional
	tst.b source.NameToken.Qualifier(a1)
	bne.w positional
	cmpi.b #abi.PRVM_TOKEN_KIND_OP_EQ, source.NAME_TOKEN_BYTES(a1)
	bne.w positional
	move.l a0, d4
	add.l d3, d4
equal
	cmp.l a0, d4
	bls.w bad
	cmpi.b #61, (a0)+
	bne.w equal
	cmp.l a0, d4
	bls.w bad
	cmpi.b #61, (a0)
	beq.w positional
	move.w source.NameToken.Id(a1), named.Argument.Key(a2)
	move.w #1, named.Argument.Reserved(a2)
	addq.l #source.NAME_TOKEN_BYTES+1, named.Argument.Packed(a2)
	cmpi.l #source.NAME_TOKEN_BYTES+1, d1
	bls.w bad
trim
	cmp.l a0, d4
	bls.w bad
	cmpi.b #32, (a0)
	beq.w space
	cmpi.b #9, (a0)
	bne.w trimmed
space
	addq.l #1, a0
	bra.w trim
trimmed
	move.l a0, named.Argument.Text(a2)
	sub.l a0, d4
	move.l d4, named.Argument.TextBytes(a2)
positional
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d4/a0-a1
	tst.l d0
	rts
	.bend  ; ordinaryArgument
