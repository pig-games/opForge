; @opforge-owner: opforge.assembler.language.templates
; Typed final actuals use the replay owner's capture handles. Only scalar
; arguments enter the packed argument pool.
	.priv
; A0=plan arena bytes,A2=actual,A3=its row,A5=ordinary binder,A6=session.
; D5=prior named flag,D7=row index. Extend a selected final list through the
; last row, including the original operand commas. D0/status; others kept.
collectBodyTail	.block
	movem.l d1-d4/a0-a4, -(sp)
	movea.l NamedLocal.Definition(a5), a4
	move.l Def.BodyParameter(a4), d2
	bne.w selected
	tst.l Def.DataList(a4)
	beq.w good
	move.w Def.ParamCount(a4), d2
selected
	subq.l #1, d2
	tst.w named.Argument.Reserved(a2)
	bne.w namedBody
	tst.w d5
	bne.w good
	cmp.l d7, d2
	bne.w good
	bra.w extend
namedBody
	add.w d2, d2
	moveq #0, d0
	move.w named.Argument.Key(a2), d0
	moveq #0, d1
	move.w Def.Parameter(a4, d2.w), d1
	movea.l NamedLocal.Scope(a5), a0
	bsr.w parameterEqual
	bne.w good
	movea.l State.Plans(a6), a0
	movea.l memory.Block.Pointer(a0), a0
extend
	move.l NamedLocal.Count(a5), d1
	subq.l #1, d1
	sub.l d7, d1
	lsl.l #5, d1
	adda.l d1, a3
	cmpi.w #9, plans.Row.Kind(a3)
	bne.w bad
	move.l OrdinaryNamed.Record(a5), d1
	add.l plans.Row.PackedEnd(a3), d1
	move.l d1, named.Argument.PackedEnd(a2)
	move.l a0, d1
	add.l plans.Row.SpellingEnd(a3), d1
	sub.l named.Argument.Text(a2), d1
	bcs.w bad
	move.l d1, named.Argument.TextBytes(a2)
	move.l d7, d1
	addq.l #1, d1
	move.l d1, NamedLocal.Count(a5)
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d4/a0-a4
	tst.l d0
	rts
	.bend  ; collectBodyTail

; A2=body actual or zero,A4=unpublished invocation,A5=binder,A6=session.
; Retain the original handle when forwarding; acquire only new bodies.
; D0/CCR=status; all other registers preserved.
bindBody	.block
	movem.l d1-d3/a0-a3, -(sp)
	movea.l NamedLocal.Scope(a5), a1
	tst.w layout.State.PreviewBinding(a1)
	bne.w preview
	moveq #0, d1
	move.l a2, d0
	beq.w acquire
	movea.l named.Argument.Packed(a2), a0
	move.l named.Argument.PackedEnd(a2), d0
	sub.l a0, d0
	moveq #1, d1  ; inline instruction
	cmpi.l #1+source.NAME_TOKEN_BYTES, d0
	bne.w acquire
	cmpi.b #abi.PRVM_TOKEN_KIND_DOT, (a0)+
	bne.w acquire
	cmpi.b #source.TOKEN_NAME_MAX, (a0)
	bhi.w acquire
	tst.b source.NameToken.Qualifier(a0)
	bne.w acquire
	moveq #0, d0
	move.w source.NameToken.Id(a0), d0
	movea.l a1, a0
	bsr.w bodyReference
	tst.l d1
	bne.w publish
	jsr scopes.classifyDirective
	moveq #1, d1
	cmpi.l #scopes.KEY_BLOCK, d0
	bne.w acquire
	moveq #2, d1  ; grouped body
acquire
	movea.l State.CaptureBody(a6), a3
	cmpa.w #0, a3
	beq.w bad
	movea.l State.ParserContext(a6), a0
	movea.l a2, a1
	jsr (a3)
	bne.w done
	tst.l d1
	beq.w bad
publish
	move.l d1, CallFrame.BodyHandle(a4)
preview
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d3/a0-a3
	tst.l d0
	rts
	.bend  ; bindBody

; A3=definition,A4=invocation,A6=session,D7=formal index. Keep a lexical
; reference in fragment spelling so lexical and numeric expansion agree.
; D0/CCR=status; other registers preserved.
bodySpelling	.block
	movem.l d1-d3/a0-a2, -(sp)
	movea.l State.Plans(a6), a0
	move.l Def.HeaderPlan(a3), d1
	jsr plans.resolve
	bne.w done
	move.l d7, d0
	lsl.l #5, d0
	lea plans.HEADER_BYTES+plans.ROW_BYTES(a1, d0.l), a1
	move.l plans.Row.SpellingStart(a1), d1
	move.l plans.Row.SpellingEnd(a1), d2
	sub.l d1, d2
	bls.w bad
	moveq #0, d3
	move.w TEXT_BYTES(a4), d3
	lea TEXT(a4), a2
	adda.w d3, a2
	addq.l #1, d3
	add.l d2, d3
	cmpi.l #TEXT_LIMIT, d3
	bhi.w bad
	move.w d3, TEXT_BYTES(a4)
	movea.l memory.Block.Pointer(a0), a0
	adda.l d1, a0
	move.b #'.', (a2)+
	subq.w #1, d2
copy
	move.b (a0)+, (a2)+
	dbra d2, copy
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d3/a0-a2
	tst.l d0
	rts
	.bend  ; bodySpelling

; A0=scope,A6=template session,D0=unqualified leaf. D1=currently visible
; captured formal handle or zero. D0 and all other registers preserved.
bodyReference	.block
	movem.l d0/d2/a0-a4, -(sp)
	movea.l a0, a4
	movea.l a6, a0
	bsr.w activeBodyFrame
	beq.w absent
	move.l (sp), d0
	movea.l a4, a0
	bsr.w lookupLocal
	beq.w formal
	tst.w Local.Dynamic(a3)
	bne.w absent
	move.l Local.Handle(a3), d1
	bra.w done
formal
	movea.l a6, a0
	bsr.w frameDefinition
	move.l Def.BodyParameter(a2), d2
	beq.w absent
	subq.w #1, d2
	add.w d2, d2
	move.w Def.Parameter(a2, d2.w), d1
	movea.l a4, a0
	bsr.w parameterEqual
	bne.w absent
	move.l CallFrame.BodyHandle(a1), d1
	bra.w done
absent
	moveq #0, d1
done
	movem.l (sp)+, d0/d2/a0-a4
	tst.l d1
	rts
	.bend  ; bodyReference

; A0=template state. D0/CCR=capture handle or zero, A1=current frame if
; present. Other registers preserved. The cursor cannot see suspended locals.
activeBodyFrame	.block
	moveq #0, d0
	move.w State.Depth(a0), d0
	cmp.w State.Floor(a0), d0
	bls.w absent
	subq.w #1, d0
	mulu.w #FRAME_BYTES, d0
	lea FRAMES(a0), a1
	adda.l d0, a1
	move.l CallFrame.BodyHandle(a1), d0
	rts
absent
	moveq #0, d0
	rts
	.bend  ; activeBodyFrame

	.pub
; A0=template state. D0/CCR=nonzero while expanding a typed body owner.
; Other registers preserved.
hasCapturedBody	.block
	move.l a1, -(sp)
	bsr.w activeBodyFrame
	movea.l (sp)+, a1
	rts
	.bend  ; hasCapturedBody

SPLICE_NAME_EXPECTED = 2
; A0=writer record,A1=scope,A2=template state. D0/CCR=status,
; D1=static capture, zero ordinary, or bit31|layout slot with D2=choices.
; Other registers preserved.
spliceBody	.block
	movem.l d3-d4/a0-a3/a6, -(sp)
	movea.l a2, a6
	bsr.w spliceHead
	tst.l d0
	beq.w ordinary
	lea source.RECORD_HEADER_BYTES(a0), a3
	cmpa.l a3, a2
	bne.w bad  ; a splice cannot own a declaration of its own
	lea 1+source.NAME_TOKEN_BYTES(a2), a3
	moveq #0, d2
	move.b source.RecordHeader.Length(a0), d2
	addq.l #1, d2
	add.l a0, d2
	sub.l a3, d2
	cmpi.l #1+source.NAME_TOKEN_BYTES, d2
	bne.w syntax
	cmpi.b #abi.PRVM_TOKEN_KIND_DOT, (a3)+
	bne.w syntax
reference
	cmpi.b #source.TOKEN_NAME_MAX, (a3)
	bhi.w bad
	tst.b source.NameToken.Qualifier(a3)
	bne.w bad
	moveq #0, d0
	move.w source.NameToken.Id(a3), d0
	move.l d0, d4
	movea.l a1, a2
	movea.l a6, a0
	bsr.w activeBodyFrame
	beq.w bad
	movea.l a2, a0
	move.l d4, d0
	bsr.w lookupLocal
	beq.w staticBody
	tst.w Local.Dynamic(a3)
	beq.w staticBody
	moveq #0, d1
	move.w Local.Slot(a3), d1
	bset #LAYOUT_LOCAL_BIT, d1
	move.l Local.Choices(a3), d2
	moveq #0, d0
	bra.w done
staticBody
	moveq #0, d2
	bsr.w bodyReference
	beq.w bad
	moveq #0, d0
	bra.w done
ordinary
	moveq #0, d1
	moveq #0, d0
	bra.w done
syntax
	moveq #0, d1
	moveq #SPLICE_NAME_EXPECTED, d0
	bra.w done
bad
	moveq #0, d1
	moveq #1, d0
done
	movem.l (sp)+, d3-d4/a0-a3/a6
	tst.l d0
	rts
	.bend  ; spliceBody

	.priv
; A0=record,A1=scope. D0=1 for the shared splice head, A2=dot on match.
spliceHead	.block
	jsr scopes.directiveHead
	bne.w ordinary
	tst.b 4(a2)
	bne.w ordinary
	move.l a0, -(sp)
	move.l d1, d0
	movea.l a1, a0
	jsr scopes.classifyDirective
	movea.l (sp)+, a0
	cmpi.l #scopes.KEY_SPLICE, d0
	bne.w ordinary
	moveq #1, d0
	rts
ordinary
	moveq #0, d0
	rts
	.bend  ; spliceHead
