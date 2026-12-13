; @opforge-owner: opforge.assembler.prepare.frontend
; Select an already-defined profile template before ordinary statement
; dispatch. Work only on the private replay rows. Never intern a failed
; candidate, replay a skipped declaration, or modify the capture record.
profileCall	.block
	movem.l d2/d4-d7/a0-a4, -(sp)
	move.l d1, d7
	beq.w good
	movea.l Frame.Package(a5), a0
	jsr profileImport.family
	bne.w good
	move.l #1<<binding_records.EXACT_LEAF_BIT, SCOPE_STATE+layout.State.DeclarationFlags(a6)
	lea TOKENS(a6), a3
	btst #capture.PRIOR_BIT, BOUND_FLAGS(a6)
	beq.w ordinary
	cmpi.l #3, d7
	bne.w bad
	lea 2*writer.TOKEN_BYTES(a3), a3
	bra.w original
ordinary
	cmpi.w #tokens.KIND_IDENTIFIER, writer.Token.Kind(a3)
	bne.w good
	cmpi.l #1, writer.Token.Start(a3)
	beq.w original
	movea.l a6, a4
	adda.l #TEMPLATE_STATE, a4
	tst.w templates.State.Count(a4)
	beq.w good
	tst.w templates.State.Open(a4)
	bne.w good
	bra.w spelling
original
	; TKVM folds identifier lexemes. A definition or a prior-name
	; operand needs the original spelling, even with no templates yet.
	bsr.w physicalName
	bne.w bad
	lea LEXEMES(a6), a1
	adda.l writer.Token.Offset(a3), a1
	tst.l d2
	beq.w good
copy
	move.b (a0)+, (a1)+
	subq.l #1, d2
	bne.w copy
	bra.w good
physicalName
	movea.l CAPTURE_RECORD(a6), a1
	jsr capture.spellingView
	move.l writer.Token.Start(a3), d2
	subq.l #1, d2
	sub.l d1, d2
	bcs.w unavailable
	sub.l d2, d0
	bcs.w unavailable
	adda.l d2, a0
	move.l writer.Token.Length(a3), d2
	cmp.l d2, d0
	blo.w unavailable
	moveq #0, d0
	rts
unavailable
	moveq #1, d0
	rts
spelling
	bsr.w physicalName
	bne.w bad
	move.l d2, d0
	lea LEXEMES+1(a6), a2
	adda.l d3, a2
	movea.l a2, a1
	move.l #LEXEME_BYTES-1, d1
	sub.l d3, d1
	bls.w bad
	jsr translation.callName
	bne.w good
	move.w templates.State.Count(a4), d4
	movea.l templates.DEFS+memory.Block.Pointer(a4), a4
next
	tst.w templates.Def.Kind(a4)
	bne.w advance
	moveq #0, d0
	move.w templates.Def.Name(a4), d0
	movea.l a2, a0
	bsr.w exactTemplateName
	bmi.w bad
	beq.w selected
advance
	adda.w #templates.DEF_BYTES, a4
	subq.w #1, d4
	bne.w next
good
	move.l d7, d1
	moveq #0, d0
	bra.w done
selected
	move.l d1, d5
	movea.l CAPTURE_RECORD(a6), a1
	jsr capture.spellingView
	move.l writer.Token.End(a3), d2
	subq.l #1, d2
	sub.l d1, d2
	bcs.w bad
	sub.l d2, d0
	bcs.w bad
	adda.l d2, a0
	jsr translation.callOperands
	bne.w bad
	move.l d5, d1
	cmpi.l #TOKEN_CAPACITY, d7
	bhs.w bad
	move.l d7, d0
	mulu.w #writer.TOKEN_BYTES, d0
	lea 0(a3, d0.l), a0
	lea writer.TOKEN_BYTES(a0), a1
shift
	move.l -(a0), -(a1)
	cmpa.l a3, a0
	bhi.w shift
	move.b #'.', -1(a2)
	move.w #tokens.KIND_DOT, writer.Token.Kind(a3)
	clr.w writer.Token.Reserved(a3)
	move.l d3, writer.Token.Offset(a3)
	move.l #1, writer.Token.Length(a3)
	move.l writer.Token.Start(a3), writer.Token.End(a3)
	subq.l #1, writer.Token.Start(a3)
	addq.l #1, d3
	move.l d3, writer.TOKEN_BYTES+writer.Token.Offset(a3)
	move.l d1, writer.TOKEN_BYTES+writer.Token.Length(a3)
	add.l d1, d3
	addq.l #1, d7
	bra.w good
bad
	moveq #1, d0
done
	movem.l (sp)+, d2/d4-d7/a0-a4
	tst.l d0
	rts
	.bend  ; profileCall
