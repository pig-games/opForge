; Part of opforge.vm.exvm.runtime; constructor observation, no separate parser.
; Constructor observation shares grammar execution and never resolves a name.
; Helpers preserve all registers. Event offsets are bounded by TokenBytes<=65535.
syntaxLeaf	.block
	cmpi.l #MODE_SYNTAX, Request.Mode(a5)
	bne.w inactive
	movem.l d0-d2/a0, -(sp)
	clr.b State.Event+SyntaxEvent.Detail(a6)
	clr.w State.Event+SyntaxEvent.Arity(a6)
	clr.l State.Event+SyntaxEvent.NameStart(a6)
	move.l State.Cursor(a6), d0
	move.l d0, d1
	moveq #0, d2
	move.w State.TokenBytes(a6), d2
	add.l d2, d1
	cmpi.l #65535, d0
	bhi.w invalid
	cmpi.l #65535, d1
	bhi.w invalid
	move.w d0, State.Event+SyntaxEvent.Start(a6)
	move.w d1, State.Event+SyntaxEvent.End(a6)
	bra.w done
invalid
	move.l #STATUS_PROGRAM, State.EmitStatus(a6)
done
	movem.l (sp)+, d0-d2/a0
inactive
	rts
	.bend  ; syntaxLeaf

; Initialize a composite from the leftmost popped child and current cursor.
syntaxBase	.block
	clr.b State.Event+SyntaxEvent.Detail(a6)
	clr.w State.Event+SyntaxEvent.Arity(a6)
	clr.l State.Event+SyntaxEvent.NameStart(a6)
	move.w State.ChildStart+2(a6), State.Event+SyntaxEvent.Start(a6)
	move.w State.Cursor+2(a6), State.Event+SyntaxEvent.End(a6)
	rts
	.bend  ; syntaxBase

syntaxOperation	.block
	cmpi.l #MODE_SYNTAX, Request.Mode(a5)
	bne.w inactive
	movem.l d0-d1, -(sp)
	bsr.w syntaxBase
	move.w State.OperatorKind(a6), d0
	move.b d0, State.Event+SyntaxEvent.Kind(a6)
	move.w State.OperatorDetail(a6), d1
	move.b d1, State.Event+SyntaxEvent.Detail(a6)
	move.w d5, State.Event+SyntaxEvent.Arity(a6)
	move.w State.OperatorEnd+2(a6), State.Event+SyntaxEvent.End(a6)
	cmpi.w #SYNTAX_UNARY, d0
	bne.w emit
	move.w State.OperatorStart+2(a6), State.Event+SyntaxEvent.Start(a6)
emit
	bsr.w syntaxEmit
done
	movem.l (sp)+, d0-d1
inactive
	rts
	.bend  ; syntaxOperation

syntaxSequence	.block
	cmpi.l #MODE_SYNTAX, Request.Mode(a5)
	bne.w inactive
	movem.l d0/a0, -(sp)
	lea 12(sp), a0
	bsr.w syntaxBase
	move.b #SYNTAX_LIST, State.Event+SyntaxEvent.Kind(a6)
	move.w Sequence.Count+2(a0), State.Event+SyntaxEvent.Arity(a6)
	move.w Sequence.TokenStart+2(a0), State.Event+SyntaxEvent.Start(a6)
	cmpi.l #NONE, Sequence.Name(a0)
	beq.w emit
	move.b #SYNTAX_CALL, State.Event+SyntaxEvent.Kind(a6)
	move.l Sequence.TokenStart(a0), d0
	addq.l #1, d0
	move.w d0, State.Event+SyntaxEvent.NameStart(a6)
	addq.l #source.NAME_TOKEN_BYTES, d0
	move.w d0, State.Event+SyntaxEvent.NameEnd(a6)
emit
	bsr.w syntaxEmit
done
	movem.l (sp)+, d0/a0
inactive
	rts
	.bend  ; syntaxSequence

syntaxStruct	.block
	cmpi.l #MODE_SYNTAX, Request.Mode(a5)
	bne.w inactive
	movem.l d0/a0, -(sp)
	lea 12(sp), a0
	bsr.w syntaxBase
	move.b #SYNTAX_STRUCT, State.Event+SyntaxEvent.Kind(a6)
	move.w Sequence.Count+2(a0), State.Event+SyntaxEvent.Arity(a6)
	move.l Sequence.TokenStart(a0), d0
	move.w d0, State.Event+SyntaxEvent.Start(a6)
	move.w d0, State.Event+SyntaxEvent.NameStart(a6)
	addq.l #source.NAME_TOKEN_BYTES, d0
	move.w d0, State.Event+SyntaxEvent.NameEnd(a6)
	bsr.w syntaxEmit
done
	movem.l (sp)+, d0/a0
inactive
	rts
	.bend  ; syntaxStruct

syntaxField	.block
	cmpi.l #MODE_SYNTAX, Request.Mode(a5)
	bne.w inactive
	movem.l d0/a0, -(sp)
	lea 12(sp), a0
	bsr.w syntaxBase
	move.b #SYNTAX_FIELD, State.Event+SyntaxEvent.Kind(a6)
	move.w State.ChildEnd+2(a6), State.Event+SyntaxEvent.End(a6)
	move.w #1, State.Event+SyntaxEvent.Arity(a6)
	moveq #0, d0
	move.w Sequence.Close(a0), d0
	move.w d0, State.Event+SyntaxEvent.Start(a6)
	move.w d0, State.Event+SyntaxEvent.NameStart(a6)
	addq.l #source.NAME_TOKEN_BYTES, d0
	move.w d0, State.Event+SyntaxEvent.NameEnd(a6)
	bsr.w syntaxEmit
done
	movem.l (sp)+, d0/a0
inactive
	rts
	.bend  ; syntaxField

syntaxIndex	.block
	cmpi.l #MODE_SYNTAX, Request.Mode(a5)
	bne.w inactive
	move.l d0, -(sp)
	bsr.w syntaxBase
	move.b #SYNTAX_INDEX, State.Event+SyntaxEvent.Kind(a6)
	move.w #2, State.Event+SyntaxEvent.Arity(a6)
	bsr.w syntaxEmit
done
	move.l (sp)+, d0
inactive
	rts
	.bend  ; syntaxIndex

syntaxMember	.block
	cmpi.l #MODE_SYNTAX, Request.Mode(a5)
	bne.w inactive
	move.l d0, -(sp)
	bsr.w syntaxBase
	move.b #SYNTAX_MEMBER, State.Event+SyntaxEvent.Kind(a6)
	move.w #1, State.Event+SyntaxEvent.Arity(a6)
	move.l State.MetadataStart(a6), d0
	move.w d0, State.Event+SyntaxEvent.NameStart(a6)
	addq.l #source.NAME_TOKEN_BYTES, d0
	move.w d0, State.Event+SyntaxEvent.NameEnd(a6)
	bsr.w syntaxEmit
done
	move.l (sp)+, d0
inactive
	rts
	.bend  ; syntaxMember

; Atomically publishes only at compile success. Capacity failure is deferred so
; later syntax/depth/step failures retain existing parser error precedence.
syntaxEmit	.block
	cmpi.l #MODE_SYNTAX, Request.Mode(a5)
	bne.w inactive
	movem.l d0-d2/a0-a1, -(sp)
	; Constructor extents serve the tape; diagnostic spans can start at the
	; operator or at the diagnostic anchor of a postfix base.
	move.w State.Event+SyntaxEvent.Start(a6), State.Anchor(a6)
	move.b State.Event+SyntaxEvent.Kind(a6), d0
	cmpi.b #SYNTAX_UNARY, d0
	blo.w anchorReady
	cmpi.b #SYNTAX_RANGE, d0
	bhi.w postfix
	move.w State.OperatorStart+2(a6), State.Anchor(a6)
	bra.w anchorReady
postfix
	cmpi.b #SYNTAX_INDEX, d0
	blo.w anchorReady
	move.w State.ChildAnchor(a6), State.Anchor(a6)
anchorReady
	move.l Request.Output(a5), d0
	or.l Request.OutputBytes(a5), d0
	beq.w done
	tst.l State.EmitStatus(a6)
	bne.w done
	move.l Request.OutputBytes(a5), d0
	sub.l State.Used(a6), d0
	bcs.w overflow
	cmpi.l #SYNTAX_EVENT_BYTES, d0
	blo.w overflow
	movea.l Request.Output(a5), a1
	adda.l State.Used(a6), a1
	lea State.Event(a6), a0
	moveq #SYNTAX_EVENT_BYTES-1, d0
copy
	move.b (a0)+, (a1)+
	dbf d0, copy
	addi.l #SYNTAX_EVENT_BYTES, State.Used(a6)
	bra.w done
overflow
	move.l #STATUS_OUTPUT, State.EmitStatus(a6)
done
	movem.l (sp)+, d0-d2/a0-a1
inactive
	rts
	.bend  ; syntaxEmit
