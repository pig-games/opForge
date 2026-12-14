; @opforge-owner: opforge.assembler.prepare.output_metadata
; A0=selected Lexical, A1=owned block, D0=local ID. Keep the requested
; external spelling independent of first-use case and module visibility.
; Rows are [id.w, bytes.w, exact spelling, even pad], sorted as unsigned
; bytes. Reject duplicates before publication. D0/CCR=status.
	.pub
addExport	.block
	movem.l d1-d7/a0-a6, -(sp)
	move.l d0, d7
	movea.l a1, a6
	cmpa.w #0, a0
	beq.w bad
	cmpi.l #3, Lexical.TokenCount(a0)
	bne.w bad
	movea.l Lexical.Tokens(a0), a1
	lea 2*source.TOKEN_BYTES(a1), a1
	cmpi.w #tokens.KIND_IDENTIFIER, source.Token.Kind(a1)
	bne.w bad
	move.l Lexical.SourceBytes(a0), d2
	move.l Lexical.SpellingStart(a0), d3
	movea.l Lexical.Source(a0), a0
	move.l source.Token.Start(a1), d0
	move.l source.Token.End(a1), d1
	jsr syntax.rawSpan
	bne.w bad
	movea.l a1, a5
	move.l d1, d6
	beq.w bad
	cmpi.l #255, d6
	bhi.w bad
	move.l d6, d5
	addq.l #5, d5
	bclr #0, d5
	movea.l a6, a0
	move.l memory.Block.Used(a6), d0
	add.l d5, d0
	jsr memory.reserve
	bne.w bad
	movea.l memory.Block.Pointer(a6), a4
	move.l memory.Block.Used(a6), d4
next
	tst.l d4
	beq.w insert
	cmp.w (a4), d7
	beq.w bad
	lea 4(a4), a1
	movea.l a5, a0
	moveq #0, d3
	move.w 2(a4), d3
	move.l d6, d2
compare
	tst.l d2
	beq.w shorter
	tst.l d3
	beq.w advance
	cmpm.b (a1)+, (a0)+
	blo.w insert
	bhi.w advance
	subq.l #1, d2
	subq.l #1, d3
	bra.w compare
shorter
	tst.l d3
	beq.w bad
	bra.w insert
advance
	moveq #0, d0
	move.w 2(a4), d0
	addq.l #5, d0
	bclr #0, d0
	adda.l d0, a4
	sub.l d0, d4
	bra.w next
insert
	lea 0(a4, d4.l), a0
	lea 0(a0, d5.l), a1
	tst.l d4
	beq.w save
shift
	move.w -(a0), -(a1)
	subq.l #2, d4
	bne.w shift
save
	clr.w -2(a4, d5.l)
	move.w d7, (a4)+
	move.w d6, (a4)+
copy
	move.b (a5)+, (a4)+
	subq.l #1, d6
	bne.w copy
	add.l d5, memory.Block.Used(a6)
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; addExport
	.priv
